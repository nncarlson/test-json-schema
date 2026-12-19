submodule (json_schema) validate_view_impl

  use iso_fortran_env, only: int64
  use ieee_arithmetic, only: ieee_is_finite
  use schema_instance, only: child_iterator, null_tag, bool_tag, number_tag, string_tag, array_tag, object_tag
  use schema_paths, only: token, index_token, lookup
  use schema_operands, only: compare, divisible, equal, contains_value, find_duplicate
  implicit none

  ! One context per instance location. References and branches share it.
  ! Descending to a member or item starts a separate traversal, so a
  ! recursive schema can visit the same node at a deeper location.
  type evaluation_context
    character(:), allocatable :: path  ! JSON Pointer into the instance
    logical, allocatable :: active(:)  ! graph nodes on the current traversal path
  end type

  ! Each application of a schema has its own outcome. Branches can inspect
  ! or discard it independently. Only the root outcome reaches the caller.
  type, extends(validation_result) :: evaluation_result
  end type

  ! All adapters supply member names as character strings. Borrow the
  ! iterator's returned name while applying its schema, without reading
  ! the member value or constructing an instance in either representation.
  type, extends(instance_view) :: name_view
  contains
    procedure :: begin => begin_name
  end type

contains

  ! A name is always a scalar, so it has no children to iterate over.
  subroutine begin_name(this, it)
    class(name_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it
  end subroutine begin_name

  logical function matches(value, allowed)
    class(instance_view), intent(in) :: value
    logical, intent(in) :: allowed(:)

    matches = .false.
    select case (value%tag)
    case (number_tag)
      if (value%numeric%integral_storage) then
        matches = allowed(integer_id) .or. allowed(number_id)
      else
        associate (r => value%numeric%r)
          if (ieee_is_finite(r)) matches = allowed(number_id) .or. (allowed(integer_id) .and. r == aint(r))
        end associate
      end if
    case (bool_tag)
      matches = allowed(boolean_id)
    case (string_tag)
      matches = allowed(string_id)
    case (null_tag)
      matches = allowed(null_id)
    case (object_tag)
      matches = allowed(object_id)
    case (array_tag)
      matches = allowed(array_id)
    end select
  end function matches


  module procedure validate_view

    type(evaluation_context) :: context
    type(evaluation_result) :: outcome
    character(:), allocatable :: errmsg

    if (.not.allocated(this%rules)) then
      result%error = diagnostic(category='runtime', code='uncompiled', message='Schema has not been compiled')
      return
    end if
    call value%check(errmsg)
    if (allocated(errmsg)) then
      result%error = diagnostic(category='runtime', code='instance', message=errmsg)
      return
    end if
    context%path = ''
    call evaluate(this%rules, this%rules%entry, value, context, outcome)

    ! Transfer the public result without copying diagnostic strings.
    result%valid = outcome%valid
    call move_alloc(outcome%error, result%error)
    call move_alloc(outcome%details, result%details)
  end procedure validate_view

  ! Numeric assertions apply only to numbers. Return the first failed
  ! keyword index, or zero when all applicable bounds are satisfied.

  integer function failed_bound(value, rules) result(failed)

    class(instance_view), intent(in) :: value
    type(numeric_rules), intent(in) :: rules

    integer :: k, order

    failed = 0
    if (value%tag /= number_tag) return
    do k=1, size(bound_names)
      if (.not.rules%present(k)) cycle
      order = compare(value%numeric, rules%bound(k))
      select case (k)
      case (minimum)
        if (order < 0) failed = k
      case (maximum)
        if (order > 0) failed = k
      case (exclusive_minimum)
        if (order <= 0) failed = k
      case (exclusive_maximum)
        if (order >= 0) failed = k
      end select
      if (failed /= 0) return
    end do

  end function failed_bound

  ! A new instance location starts a fresh traversal. Only applicators on
  ! the same instance need to track active nodes to detect cycles.

  recursive subroutine evaluate(rules, id, value, context, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(out) :: result

    associate (node => rules%nodes(id))
      if (.not.allocated(node%reference) .and. .not.allocated(node%composition) .and. &
          .not.allocated(node%conditional) .and. .not.allocated(node%dependent_schemas)) then
        call evaluate_local(rules, id, value, context%path, result)
        return
      end if
    end associate
    ! Allocate only for same-location traversal. evaluate_same clears its
    ! marks on return, so siblings can reuse the storage without a reset.
    if (.not.allocated(context%active)) allocate(context%active(rules%used), source=.false.)
    call evaluate_same(rules, id, value, context, result)

  end subroutine evaluate

  ! Mark only the current evaluation path. Sibling branches may legitimately
  ! share a target. Follow chains of references without growing the call stack.

  recursive subroutine evaluate_same(rules, id, value, context, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(out) :: result

    integer :: current, previous, j

    ! A reference can enter a branch directly, then lead back to the
    ! enclosing group. In that case a branch edge closes the cycle.
    if (context%active(id)) then
      associate (node => rules%nodes(id))
        result%error = diagnostic('runtime', 'cycle', rules%resources(node%resource_id)%source, &
            node%pointer, context%path, 'Schema cycle at the same instance location')
      end associate
      return
    end if

    current = id
    do
      context%active(current) = .true.
      call evaluate_local(rules, current, value, context%path, result)
      if (.not.result%valid) exit
      associate (node => rules%nodes(current))
        ! All triggered schemas apply to this object at its current path.
        ! A dependency does not claim the trigger for additionalProperties.
        if (value%tag == object_tag .and. allocated(node%dependent_schemas)) then
          associate (map => node%dependent_schemas)
            do j=1,size(map%names)
              if (.not.value%mapped(map%names(j)%text)) cycle
              call evaluate_same(rules, map%children(j), value, context, result)
              if (.not.result%valid) exit
            end do
          end associate
          if (.not.result%valid) exit
        end if
        if (allocated(node%composition)) then
          call evaluate_composition(rules, node, value, context, result)
          if (.not.result%valid) exit
        end if
        if (allocated(node%conditional)) then
          call evaluate_conditional(rules, node%conditional, value, context, result)
          if (.not.result%valid) exit
        end if
        if (.not.allocated(node%reference)) exit
        if (context%active(node%reference%target)) then
          result%valid = .false.
          result%error = diagnostic('runtime', 'cycle', rules%resources(node%resource_id)%source, &
              node%pointer//'/$ref', context%path, 'Reference cycle at the same instance location')
          exit
        end if
        current = node%reference%target
      end associate
    end do

    ! Retrace this call's reference chain, leaving enclosing calls active.
    previous = id
    do while (previous /= current)
      context%active(previous) = .false.
      previous = rules%nodes(previous)%reference%target
    end do
    context%active(current) = .false.

  end subroutine evaluate_same

  ! A mismatch in "if" selects "else". Discard the predicate's assertion
  ! diagnostics, but propagate any failure to complete its evaluation.
  ! A missing branch leaves the successful result so far unchanged.
  recursive subroutine evaluate_conditional(rules, cond, value, context, result)

    type(graph), intent(in) :: rules
    type(conditional_rules), intent(in) :: cond
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(inout) :: result

    type(evaluation_result) :: predicate
    integer :: branch

    if (cond%predicate == 0) return
    if (cond%when_true == 0 .and. cond%when_false == 0) return
    call evaluate_same(rules, cond%predicate, value, context, predicate)
    if (predicate%failed()) then
      result = predicate
      return
    end if
    branch = merge(cond%when_true, cond%when_false, predicate%valid)
    if (branch /= 0) call evaluate_same(rules, branch, value, context, result)

  end subroutine evaluate_conditional

  ! Count successful branches independently. A runtime error aborts the
  ! evaluation even when another branch would satisfy the group.

  recursive subroutine evaluate_composition(rules, node, value, context, result)

    type(graph), intent(in) :: rules
    type(schema_node), intent(in) :: node
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(inout) :: result

    type(evaluation_result) :: branch
    integer :: k

    associate (comp => node%composition, source => rules%resources(node%resource_id)%source)
      do k=1, size(comp%groups)
        if (.not.allocated(comp%groups(k)%children)) cycle
        call evaluate_group(rules, node, k, value, context, result)
        if (.not.result%valid) return
      end do
      if (comp%negated == 0) return
      call evaluate_same(rules, comp%negated, value, context, branch)
      if (branch%valid) then
        result%valid = .false.
        result%error = diagnostic('invalid', 'not', source, node%pointer//'/not', context%path, &
            'The excluded schema matched')
      else if (branch%error%category /= 'invalid') then
        result = branch
      end if
    end associate

  end subroutine evaluate_composition


  recursive subroutine evaluate_group(rules, node, k, value, context, result)

    type(graph), intent(in) :: rules
    type(schema_node), intent(in) :: node
    integer, intent(in) :: k
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(inout) :: result

    type(evaluation_result), allocatable :: branches(:)
    integer :: j, n, matched, count, child, ndetails
    character(:), allocatable :: key, message
    character(32) :: buf

    associate (ids => node%composition%groups(k)%children)
      n = size(ids)
      allocate(branches(n))
      matched = 0
      do j=1, n
        call evaluate_same(rules, ids(j), value, context, branches(j))
        if (branches(j)%valid) then
          matched = matched+1
        else if (branches(j)%error%category /= 'invalid') then
          result = branches(j)
          return
        end if
      end do

      select case (k)
      case (all_of)
        if (matched == n) return
        message = 'Expected every branch to match'
      case (any_of)
        if (matched > 0) return
        message = 'No branch matched'
      case (one_of)
        if (matched == 1) return
        write(buf,'(i0)') matched
        message = 'Expected exactly one matching branch, found '//trim(buf)
      end select
      key = trim(group_names(k))
      result%valid = .false.
      result%error = diagnostic('invalid', key, rules%resources(node%resource_id)%source, &
          node%pointer//'/'//key, context%path, message)

      ! For an ambiguous oneOf the successful alternatives explain the
      ! failure. Report their locations instead of unrelated mismatches.
      if (k == one_of .and. matched > 1) then
        allocate(result%details(matched))
        count = 0
        do j=1, n
          if (.not.branches(j)%valid) cycle
          count = count+1
          child = ids(j)
#ifdef INTEL_BUG20261219
          ! ifx 2026.0 loses the source and schema pointer when these
          ! allocatable strings are passed through a diagnostic constructor.
          associate (detail => result%details(count))
            detail%category = 'match'
            detail%code = key
            detail%source = result%error%source
            detail%schema_pointer = rules%nodes(child)%pointer
            detail%instance_pointer = context%path
            detail%message = 'Branch matched'
          end associate
#else
          result%details(count) = diagnostic('match', key, result%error%source, &
              rules%nodes(child)%pointer, context%path, 'Branch matched')
#endif
        end do
        return
      end if

      ! Preserve nested failures in branch order, including $ref target locations.
      count = n-matched
      do j=1, n
        if (allocated(branches(j)%details)) count = count + size(branches(j)%details)
      end do
      allocate(result%details(count))
      count = 0
      do j=1, n
        if (branches(j)%valid) cycle
        count = count + 1
        result%details(count) = branches(j)%error
        if (allocated(branches(j)%details)) then
          ndetails = size(branches(j)%details)
          result%details(count+1:count+ndetails) = branches(j)%details
          count = count + ndetails
        end if
      end do
    end associate

  end subroutine evaluate_group


  recursive subroutine evaluate_local(rules, id, value, path, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id
    class(instance_view), intent(in) :: value
    character(*), intent(in) :: path
    type(evaluation_result), intent(out) :: result

    integer :: k
    character(:), allocatable :: key

    associate (node => rules%nodes(id))
      associate (source => rules%resources(node%resource_id)%source)
        if (allocated(node%truth)) then
          if (.not.node%truth) result%error = &
              diagnostic('invalid', 'false', source, node%pointer, path, 'False schema')
        end if
        if (allocated(node%allowed)) then
          if (.not.matches(value, node%allowed)) &
            result%error = &
                diagnostic('invalid', 'type', source, node%pointer//'/type', path, 'Type mismatch')
        end if
        if (allocated(result%error)) return
        if (allocated(node%numeric)) then
          k = failed_bound(value, node%numeric)
          if (k /= 0) then
            key = trim(bound_names(k))
            result%error = diagnostic('invalid', key, source, node%pointer//'/'//key, path, &
                'Numeric bound violated')
            return
          end if
          if (value%tag == number_tag .and. allocated(node%numeric%divisor)) then
            if (.not.divisible(value%numeric, node%numeric%divisor)) then
              result%error = diagnostic('invalid', 'multipleOf', source, node%pointer//'/multipleOf', path, &
                  'Value is not an integer multiple of the divisor')
              return
            end if
          end if
        end if
        if (allocated(node%constant)) then
          if (.not.equal(value, node%constant)) then
            result%error = diagnostic('invalid', 'const', source, node%pointer//'/const', path, &
                'Value differs from constant')
            return
          end if
        end if
        if (allocated(node%choices)) then
          if (.not.contains_value(node%choices, value)) &
            result%error = diagnostic('invalid', 'enum', source, node%pointer//'/enum', path, &
                'Value is outside enumeration')
        end if
        if (allocated(result%error)) return
        select case (value%tag)
        case (string_tag)
          if (allocated(node%string_length)) &
            call check_size(node%string_length, code_points(value%text), 'Length', &
                source, node%pointer, path, result)
        case (object_tag)
          if (allocated(node%object)) call evaluate_object(rules, node, value, path, result)
        case (array_tag)
          if (allocated(node%array)) call evaluate_array(rules, node, value, path, result)
        end select
      end associate
    end associate
    result%valid = .not.allocated(result%error)

  end subroutine evaluate_local

  ! fYAJL validates UTF-8 and decodes JSON escapes before building the DOM.
  ! Each code point contributes exactly one byte outside the continuation
  ! range 0x80 through 0xBF. Include trailing blanks and embedded NULs.

  pure integer(int64) function code_points(text) result(n)
    character(*), intent(in) :: text
    integer(int64) :: i
    integer :: byte
    n = 0
    do i=1, len(text,kind=int64)
      byte = ichar(text(i:i))
      if (byte < 128 .or. byte >= 192) n = n+1
    end do
  end function


  subroutine check_size(limits, count, suffix, source, location, path, result)

    type(size_rules), intent(in) :: limits
    integer(int64), intent(in) :: count
    character(*), intent(in) :: suffix, source, location, path
    type(evaluation_result), intent(inout) :: result

    type(number) :: n
    character(:), allocatable :: key, detail

    n = number(integral_storage=.true., i=count)
    if (allocated(limits%lower)) then
      if (compare(n, limits%lower) < 0) key = 'min'//suffix
    end if
    if (allocated(limits%upper)) then
      if (compare(n, limits%upper) > 0) key = 'max'//suffix
    end if
    if (allocated(key)) then
      detail = 'Size outside bounds'
      if (suffix == 'Contains') detail = 'Number of matching items outside bounds'
      result%error = diagnostic('invalid', key, source, location//'/'//key, path, detail)
    end if

  end subroutine check_size

  recursive subroutine evaluate_object(rules, node, value, path, result)

    type(graph), intent(in) :: rules
    type(schema_node), intent(in) :: node
    class(instance_view), intent(in) :: value
    character(*), intent(in) :: path
    type(evaluation_result), intent(inout) :: result

    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item
    integer :: j, k, child
    integer(int64) :: count
    character(:), allocatable, target :: key
    type(name_view) :: name
    type(evaluation_context) :: member

    associate (obj => node%object, source => rules%resources(node%resource_id)%source)
      if (allocated(obj%required)) then
        do j=1, size(obj%required)
          key = obj%required(j)%text
          if (.not.value%mapped(key)) then
            result%error = diagnostic('invalid', 'required', source, node%pointer//'/required', path, &
                'Missing required property "'//key//'"')
            return
          end if
        end do
      end if
      if (allocated(obj%dependent_required)) then
        do j=1,size(obj%dependent_required)
          associate (dep => obj%dependent_required(j))
            if (.not.value%mapped(dep%trigger)) cycle
            do k=1,size(dep%required)
              key = dep%required(k)%text
              if (value%mapped(key)) cycle
              result%error = diagnostic('invalid', 'dependentRequired', source, &
                  node%pointer//'/dependentRequired'//token(dep%trigger), path, &
                  'Property "'//dep%trigger//'" requires property "'//key//'"')
              return
            end do
          end associate
        end do
      end if
      count = 0
      call value%begin(it)
      do while (.not.it%at_end())
        key = it%name()
        child = obj%additional
        if (allocated(obj%properties%names)) then
          j = lookup(obj%properties%names, key)
          if (j /= 0) child = obj%properties%children(j)
        end if
        if (child /= 0 .or. obj%property_names /= 0) member%path = path//token(key)
        if (obj%property_names /= 0) then
          name%tag = string_tag
          name%text => key
          call evaluate(rules, obj%property_names, name, member, result)
          if (allocated(result%error)) then
            result%error%message = result%error%message//' (property name)'
            return
          end if
        end if
        if (child /= 0) then
          item => it%value()
          call evaluate(rules, child, item, member, result)
          if (allocated(result%error)) return
        end if
        count = count+1
        call it%next
      end do
      call check_size(obj%limits, count, 'Properties', source, node%pointer, path, result)
    end associate

  end subroutine evaluate_object


  recursive subroutine evaluate_array(rules, node, value, path, result)

    type(graph), intent(in) :: rules
    type(schema_node), intent(in) :: node
    class(instance_view), intent(in) :: value
    character(*), intent(in) :: path
    type(evaluation_result), intent(inout) :: result

    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item
    integer :: child, prefix_size
    integer(int64) :: count, matched, first, second
    character(20) :: left, right
    type(evaluation_result) :: candidate
    type(evaluation_context) :: element

    associate (arr => node%array, source => rules%resources(node%resource_id)%source)
      prefix_size = 0
      if (allocated(arr%prefix)) prefix_size = size(arr%prefix)
      count = 0
      matched = 0
      call value%begin(it)
      do while (.not.it%at_end())
        child = arr%items
        if (count < prefix_size) child = arr%prefix(count+1)
        if (child /= 0 .or. arr%contains /= 0) then
          item => it%value()
          element%path = path//index_token(count)
        end if
        if (child /= 0) then
          call evaluate(rules, child, item, element, result)
          if (allocated(result%error)) return
        end if
        if (arr%contains /= 0) then
          ! A nonmatching item is ordinary. Only an evaluation failure
          ! prevents us from determining the number of matches.
          call evaluate(rules, arr%contains, item, element, candidate)
          if (candidate%failed()) then
            result = candidate
            return
          end if
          if (candidate%valid) matched = matched+1
        end if
        count = count + 1
        call it%next
      end do
      call check_size(arr%limits, count, 'Items', source, node%pointer, path, result)
      if (allocated(result%error)) return
      if (arr%unique_items) then
        call find_duplicate(value, count, first, second)
        if (first >= 0) then
          write(left,'(i0)') first
          write(right,'(i0)') second
          result%error = diagnostic('invalid', 'uniqueItems', source, node%pointer//'/uniqueItems', path, &
              'Duplicate array items at indices '//trim(left)//' and '//trim(right))
          return
        end if
      end if
      if (arr%contains == 0) return
      if (matched == 0 .and. .not.allocated(arr%match_limits%lower)) then
        result%error = diagnostic('invalid', 'contains', source, node%pointer//'/contains', path, &
            'No array item matched the schema')
        return
      end if
      call check_size(arr%match_limits, matched, 'Contains', source, node%pointer, path, result)
    end associate

  end subroutine evaluate_array

end submodule validate_view_impl
