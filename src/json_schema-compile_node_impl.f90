! Translate schema keywords into the rules and edges of a single node.
! Recursive calls compile subschemas in the same working graph. The parent
! compiler manages resource identities and links references after traversal.
submodule (json_schema:compile_impl) compile_node_impl

  use iso_fortran_env, only: int64
  use ieee_arithmetic, only: ieee_is_finite
  use json, only: json_value, json_string, json_boolean, json_object, json_object_iterator, json_array, json_array_iterator
  use json_instance, only: dom_views
  use schema_paths, only: token, index_token, lookup
  use schema_uri, only: anchor_name
  use schema_operands, only: capture, compare, get_number, factor_integer
  implicit none

contains

  module procedure compile_node

    type(dom_views), target :: operand_view
    type(json_object_iterator) :: it
    character(:), allocatable :: key, path
    integer :: k, parent, child
    type(schema_node) :: node
    type(schema_node), allocatable :: larger(:)

    ! Reserve an identity before descent. Build locally because a child
    ! can grow the array and invalidate any association with an element.
    if (builder%used == size(builder%nodes)) then
      allocate(larger(2*builder%used))
      larger(:builder%used) = builder%nodes
      call move_alloc(larger, builder%nodes)
    end if
    id = builder%used + 1
    builder%used = id
    node%pointer = location
    parent = builder%scope
    node%resource_id = parent

    select type (value)
    type is (json_boolean)
      node%truth = value%value

    type is (json_object)
      ! Resource scope must be established before the dialect and children,
      ! regardless of the order in which the keywords were written.
      it = json_object_iterator(value)
      do while (.not.it%at_end())
        if (it%name()//'!' == '$id!') then
          call identify(builder, it%value(), source, location, id, errmsg)
          if (allocated(errmsg)) return
          node%resource_id = builder%scope
          exit
        end if
        call it%next()
      end do

      it = json_object_iterator(value)
      do while (.not.it%at_end())
        key = it%name()
        if (key//'!' == '$schema!') then
          if (id /= builder%resources(node%resource_id)%root) then
            errmsg = compilation_error('schema/dialect', source, location//'/$schema', &
                'Expected $schema at resource root')
            return
          end if
          select type (v => it%value())
          type is (json_string)
            if (v%value//'!' /= dialect//'!') &
                errmsg = compilation_error('unsupported/dialect', source, location//'/$schema', &
                    'Unsupported schema dialect')
          class default
            errmsg = compilation_error('schema/dialect', source, location//'/$schema', &
                'Expected a dialect URI string')
          end select
          if (allocated(errmsg)) return
        end if
        call it%next()
      end do

      it = json_object_iterator(value)
      do while (.not.it%at_end())
        key = it%name()
        path = node%pointer//token(key)
        ! Include a sentinel so Fortran blank padding cannot hide trailing spaces.
        select case (key//'!')
        case ('$schema!','$id!')
        case ('$anchor!')
          call set_anchor(node, it%value(), source, path, errmsg)
        case ('title!', 'description!', '$comment!')
          select type (v => it%value())
          type is (json_string)
          class default
            errmsg = compilation_error('schema/annotation', source, path, 'Expected a string')
          end select
        case ('deprecated!', 'readOnly!', 'writeOnly!')
          select type (v => it%value())
          type is (json_boolean)
          class default
            errmsg = compilation_error('schema/annotation', source, path, 'Expected a boolean')
          end select
        case ('examples!')
          ! Array elements are instance data, even when they look like schemas.
          select type (v => it%value())
          type is (json_array)
          class default
            errmsg = compilation_error('schema/annotation', source, path, 'Expected an array')
          end select
        case ('default!')
          ! Arbitrary instance data. No default insertion or annotation collection.
        case ('allOf!', 'anyOf!', 'oneOf!')
          call ensure_composition(node)
          k = findloc(group_names, key, dim=1)
          call compile_list(it%value(), node%composition%groups(k)%children, &
              builder, source, path, key, errmsg)
        case ('not!')
          call ensure_composition(node)
          call compile_node(it%value(), builder, source, path, node%composition%negated, errmsg)
        case ('if!', 'then!', 'else!')
          call compile_node(it%value(), builder, source, path, child, errmsg)
          if (allocated(errmsg)) return
          if (.not.allocated(node%conditional)) allocate(node%conditional)
          select case (key)
          case ('if')
            node%conditional%predicate = child
          case ('then')
            node%conditional%when_true = child
          case ('else')
            node%conditional%when_false = child
          end select
        case ('$defs!')
          call compile_definitions(it%value(), builder, source, path, errmsg)
        case ('$ref!')
          select type (v => it%value())
          type is (json_string)
            allocate(node%reference)
            node%reference%text = v%value
          class default
            errmsg = compilation_error('schema/reference', source, path, &
                'Expected a URI reference string')
          end select
        case ('minimum!', 'maximum!', 'exclusiveMinimum!', 'exclusiveMaximum!')
          if (.not.allocated(node%numeric)) allocate(node%numeric)
          k = findloc(bound_names, key, dim=1)
          if (get_number(it%value(), node%numeric%bound(k))) then
            node%numeric%present(k) = .true.
          else
            errmsg = compilation_error('schema/bound', source, path, 'Expected a numeric bound')
          end if
        case ('multipleOf!')
          if (.not.allocated(node%numeric)) allocate(node%numeric)
          call compile_divisor(it%value(), node%numeric, source, path, errmsg)
        case ('minLength!', 'maxLength!')
          if (.not.allocated(node%string_length)) allocate(node%string_length)
          call compile_limit(it%value(), node%string_length, key, source, path, errmsg)
        case ('dependentSchemas!')
          allocate(node%dependent_schemas)
          call compile_schema_map(it%value(), node%dependent_schemas, builder, key, source, path, errmsg)
        case ('properties!', 'propertyNames!', 'required!', 'dependentRequired!', &
              'additionalProperties!', 'minProperties!', 'maxProperties!')
          if (.not.allocated(node%object)) allocate(node%object)
          call compile_object(key, it%value(), node%object, builder, source, path, errmsg)
        case ('items!', 'prefixItems!', 'minItems!', 'maxItems!', 'uniqueItems!', &
              'contains!', 'minContains!', 'maxContains!')
          if (.not.allocated(node%array)) allocate(node%array)
          call compile_array(key, it%value(), node%array, builder, source, path, errmsg)
        case ('const!')
          allocate(node%constant)
          call capture(operand_view%get(it%value()), node%constant)
        case ('enum!')
          select type (v => it%value())
          type is (json_array)
            allocate(node%choices)
            call capture(operand_view%get(v), node%choices)
          class default
            errmsg = compilation_error('schema/enum', source, path, &
                'Expected an array of possible values')
          end select
        case ('type!')
          allocate(node%allowed(size(names)), source=.false.)
          call compile_type(it%value(), node%allowed, source, path, errmsg)
        case default
          errmsg = compilation_error('unsupported/keyword', source, path, &
              'Unsupported keyword "'//key//'"')
        end select
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/form', source, node%pointer, &
          'Expected an object or boolean schema')
    end select

    builder%scope = parent
    if (allocated(errmsg)) return
    if (allocated(node%anchor)) then
      do k=1, builder%used
        if (.not.allocated(builder%nodes(k)%anchor)) cycle
        if (builder%nodes(k)%resource_id /= node%resource_id) cycle
        if (builder%nodes(k)%anchor == node%anchor) then
          errmsg = compilation_error('reference/duplicate', source, location//'/$anchor', &
              'Duplicate anchor '//node%anchor)
          return
        end if
      end do
    end if
    builder%nodes(id) = node

  end procedure compile_node


  ! Allocate the shared rules when the first composition keyword is encountered.
  subroutine ensure_composition(node)
    type(schema_node), intent(inout) :: node
    if (allocated(node%composition)) return
    allocate(node%composition)
#ifdef FLANG_BUG20261222B
    allocate(node%composition%groups(size(group_names)))
#endif
  end subroutine ensure_composition


  subroutine set_anchor(node, value, source, path, errmsg)
    type(schema_node), intent(inout) :: node
    class(json_value), intent(in) :: value
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    select type (value)
    type is (json_string)
      if (anchor_name(value%value)) then
        node%anchor = value%value
        return
      end if
    end select
    errmsg = compilation_error('schema/anchor', source, path, 'Invalid anchor name')
  end subroutine


  ! $defs reserves named subschemas for use by reference. The nodes are
  ! addressable by their pointers, so no evaluation rule is needed here.

  recursive subroutine compile_definitions(value, builder, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    type(json_object_iterator) :: it
    integer :: id
    select type (value)
    type is (json_object)
      it = json_object_iterator(value)
      do while (.not.it%at_end())
        call compile_node(it%value(), builder, source, path//token(it%name()), id, errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/definitions', source, path, 'Expected an object of schemas')
    end select
  end subroutine


  integer function array_size(value) result(n)
    type(json_array), intent(in) :: value
    type(json_array_iterator) :: it
    n = 0
    it = json_array_iterator(value)
    do while (.not.it%at_end())
      n = n+1
      call it%next
    end do
  end function

  ! Fractional divisors are valid JSON Schema but outside our integer subset.
  subroutine compile_divisor(value, rules, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(numeric_rules), intent(inout) :: rules
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    type(number) :: n
    type(integer_factors) :: divisor

    if (get_number(value,n)) then
      if (compare(n,number(integral_storage=.true., i=0_int64)) > 0) then
        if (factor_integer(n,divisor)) then
          rules%divisor = divisor
        else
          errmsg = compilation_error('unsupported/multipleOf', source, path, 'Only integer divisors are supported')
        end if
        return
      end if
    end if
    errmsg = compilation_error('schema/multipleOf', source, path, 'Expected a positive number')
  end subroutine compile_divisor


  subroutine compile_limit(value, limits, key, source, path, errmsg)

    class(json_value), intent(in) :: value
    type(size_rules), intent(inout) :: limits
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    type(number) :: n
    logical :: ok

    ok = get_number(value, n)
    if (ok) then
      if (n%integral_storage) then
        ok = n%i >= 0
      else
        ok = ieee_is_finite(n%r) .and. n%r >= 0 .and. n%r == aint(n%r)
      end if
    end if

    if (.not.ok) then
      errmsg = compilation_error('schema/size', source, path, 'Expected a nonnegative integer')
    else if (key(:3) == 'min') then
      limits%lower = n
    else
      limits%upper = n
    end if

  end subroutine compile_limit


  integer function object_size(value) result(n)
    type(json_object), intent(in) :: value
    type(json_object_iterator) :: it

    n = 0
    it = json_object_iterator(value)
    do while (.not.it%at_end())
      n = n+1
      call it%next
    end do
  end function object_size


  recursive subroutine compile_schema_map(value, map, builder, key, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(schema_map), intent(out) :: map
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    integer :: j, n
    type(json_object_iterator) :: it
    character(:), allocatable :: location

    select type (value)
    type is (json_object)
      n = object_size(value)
      allocate(map%names(n), map%children(n))
      it = json_object_iterator(value)
      do j=1,n
        map%names(j)%text = it%name()
        location = path//token(map%names(j)%text)
        call compile_node(it%value(), builder, source, location, map%children(j), errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an object of schemas')
    end select
  end subroutine compile_schema_map


  ! "required" and each entry of "dependentRequired" accept an array
  ! of distinct strings. An empty array imposes no requirements.
  subroutine compile_required(value, required, key, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(member_name), allocatable, intent(out) :: required(:)
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    type(json_array_iterator) :: it
    integer :: j
    character(:), allocatable :: location

    select type (value)
    type is (json_array)
      allocate(required(array_size(value)))
      it = json_array_iterator(value)
      do j=1,size(required)
        location = path//index_token(int(j-1,int64))
        select type (name => it%value())
        type is (json_string)
          if (lookup(required(:j-1), name%value) /= 0) then
            errmsg = compilation_error('schema/duplicate', source, location, 'Duplicate required name')
            return
          end if
          required(j)%text = name%value
        class default
          errmsg = compilation_error('schema/'//key, source, location, 'Expected a property name')
          return
        end select
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an array of names')
    end select
  end subroutine compile_required


  recursive subroutine compile_object(key, value, obj, builder, source, path, errmsg)

    character(*), intent(in) :: key, source, path
    class(json_value), intent(in) :: value
    type(object_rules), intent(inout) :: obj
    type(graph), intent(inout) :: builder
    character(:), allocatable, intent(out) :: errmsg

    integer :: j
    type(json_object_iterator) :: prop
    character(:), allocatable :: location

    select case (key)
    case ('properties')
      call compile_schema_map(value, obj%properties, builder, key, source, path, errmsg)

    case ('propertyNames')
      call compile_node(value, builder, source, path, obj%property_names, errmsg)

    case ('required')
      call compile_required(value, obj%required, key, source, path, errmsg)

    case ('dependentRequired')
      select type (value)
      type is (json_object)
        allocate(obj%dependent_required(object_size(value)))
        prop = json_object_iterator(value)
        do j=1,size(obj%dependent_required)
          associate (dep => obj%dependent_required(j))
            dep%trigger = prop%name()
            location = path//token(dep%trigger)
            call compile_required(prop%value(), dep%required, key, source, location, errmsg)
          end associate
          if (allocated(errmsg)) return
          call prop%next
        end do
      class default
        errmsg = compilation_error('schema/dependentRequired', source, path, 'Expected an object of name arrays')
      end select

    case ('additionalProperties')
      call compile_node(value, builder, source, path, obj%additional, errmsg)

    case default
      call compile_limit(value, obj%limits, key, source, path, errmsg)
    end select

  end subroutine compile_object

  ! prefixItems and the three composition groups all take nonempty arrays
  ! of schemas. Their different effects are determined during evaluation.

  recursive subroutine compile_list(value, children, builder, source, path, key, errmsg)

    class(json_value), intent(in) :: value
    integer, allocatable, intent(out) :: children(:)
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, path, key
    character(:), allocatable, intent(out) :: errmsg
    type(json_array_iterator) :: it
    integer :: j

    select type (value)
    type is (json_array)
      allocate(children(array_size(value)))
      if (size(children) == 0) then
        errmsg = compilation_error('schema/empty', source, path, 'Expected at least one schema')
        return
      end if
      it = json_array_iterator(value)
      do j=1, size(children)
        call compile_node(it%value(), builder, source, path//index_token(int(j-1,int64)), &
            children(j), errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an array of schemas')
    end select

  end subroutine compile_list


  recursive subroutine compile_array(key, value, arr, builder, source, path, errmsg)

    character(*), intent(in) :: key, source, path
    class(json_value), intent(in) :: value
    type(array_rules), intent(inout) :: arr
    type(graph), intent(inout) :: builder
    character(:), allocatable, intent(out) :: errmsg

    select case (key)
    case ('prefixItems')
      call compile_list(value, arr%prefix, builder, source, path, key, errmsg)
    case ('items')
      call compile_node(value, builder, source, path, arr%items, errmsg)
    case ('uniqueItems')
      select type (value)
      type is (json_boolean)
        arr%unique_items = value%value
      class default
        errmsg = compilation_error('schema/uniqueItems', source, path, 'Expected a boolean')
      end select
    case ('contains')
      call compile_node(value, builder, source, path, arr%contains, errmsg)
    case ('minContains','maxContains')
      call compile_limit(value, arr%match_limits, key, source, path, errmsg)
    case default
      call compile_limit(value, arr%limits, key, source, path, errmsg)
    end select

  end subroutine compile_array


  subroutine compile_type(value, allowed, source, path, errmsg)

    class(json_value), intent(in) :: value
    logical, intent(inout) :: allowed(:)
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg

    type(json_array_iterator) :: it
    character(32) :: index
    integer :: i

    select type (value)
    type is (json_array)
      it = json_array_iterator(value)
      if (it%at_end()) errmsg = compilation_error('schema/empty', source, path, &
          'Expected at least one type')
      i = 0
      do while (.not.it%at_end())
        write(index, '(i0)') i
        call add_name(it%value(), path//'/'//trim(index))
        if (allocated(errmsg)) return
        i = i+1
        call it%next
      end do
    class default
      call add_name(value, path)
    end select

  contains

    subroutine add_name(item, location)
      class(json_value), intent(in) :: item
      character(*), intent(in) :: location
      integer :: j
      select type (item)
      type is (json_string)
        do j=1, size(names)
          if (len(item%value) == len_trim(names(j)) .and. item%value == names(j)) then
            if (allowed(j)) errmsg = compilation_error('schema/duplicate', source, location, &
                'Duplicate type name')
            allowed(j) = .true.
            return
          end if
        end do
      end select
      errmsg = compilation_error('schema/type_name', source, location, &
          'Expected a JSON Schema type name')
    end subroutine

  end subroutine compile_type

end submodule compile_node_impl
