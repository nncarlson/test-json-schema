submodule (json_schema) validate_view_impl

  use iso_fortran_env, only: int8, int64, logical_kinds
  use ieee_arithmetic, only: ieee_is_finite
  use schema_instance, only: child_iterator, null_tag, bool_tag, number_tag, string_tag, array_tag, object_tag
  use schema_paths, only: token, index_token, lookup
  use schema_operands, only: compare, divisible, equal, contains_value, find_duplicate
  implicit none

  ! Each active array has one flag per graph node. Our compilers use
  ! one byte for logical(int8), but an integer kind need not be a logical
  ! kind on other processors.
  integer, parameter :: flag_kind = merge(int8, kind(.true.), any(logical_kinds == int8))

  ! An evaluation_context tracks the current location in the input data
  ! and the schema nodes actively being evaluated at that location.
  ! Applying another schema to the same input value shares the context.
  ! Evaluating a member of an object or an element of an array requires
  ! a new context.
  type evaluation_context
    character(:), allocatable :: path  ! JSON Pointer into the instance
    logical(flag_kind), allocatable :: active(:)  ! graph nodes on the current evaluation path
  end type

  ! Private validation procedures return an evaluation_result. This extends
  ! validation_result to accommodate additional bookkeeping needed during
  ! evaluation. The top-level validation procedure returns only the
  ! validation_result portion to the caller.
  type, extends(validation_result) :: evaluation_result
  end type

  ! name_view is a private helper for evaluating "propertyNames".
  ! The iterator returns a member name as a Fortran character string.
  ! name_view presents that string to evaluate_instance as an instance_view.
  type, extends(instance_view) :: name_view
  contains
    procedure :: begin => begin_name
  end type

contains

  ! Type-bound procedure for name_view.
  ! A name is always a scalar, so it has no children to iterate over.
  subroutine begin_name(this, it)
    class(name_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it
  end subroutine begin_name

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
    call evaluate_instance(this%rules, this%rules%entry, value, '', context, outcome)

    ! Transfer the public result without copying diagnostic strings.
    result%is_valid = outcome%is_valid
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

  ! Start evaluation at the root of the input or descend to a member or
  ! array element. Each container supplies a child context whose storage
  ! can be reused for successive children once evaluate_node returns.

  recursive subroutine evaluate_instance(rules, id, value, path, context, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id
    class(instance_view), intent(in) :: value
    character(*), intent(in) :: path
    type(evaluation_context), intent(inout) :: context  ! OUT using provided storage
    type(evaluation_result), intent(out) :: result

    context%path = path
    call evaluate_node(rules, id, value, context, result)

  end subroutine evaluate_instance

  ! Evaluate the schema represented by the specified node, including its
  ! applicable subschemas. Subschemas applied to the same input value share
  ! the evaluation context. Revisiting an active node at the same input
  ! location signals a cycle. Follow reference chains iteratively to bound
  ! call stack use.

  recursive subroutine evaluate_node(rules, id, value, context, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id  ! node index in rules%nodes(:)
    class(instance_view), intent(in) :: value
    type(evaluation_context), intent(inout) :: context
    type(evaluation_result), intent(out) :: result

    integer :: current, previous, j

    ! A reference can enter a branch directly, then lead back to the
    ! enclosing group. In that case a branch edge closes the cycle.
    if (allocated(context%active)) then
      if (context%active(id)) then
        associate (node => rules%nodes(id))
          result%error = diagnostic('runtime', 'cycle', rules%resources(node%resource_id)%source, &
              node%pointer, context%path, 'Schema cycle at the same instance location')
        end associate
        return
      end if
    end if

    current = id
    do
      associate (node => rules%nodes(current))
        call check_assertions(rules, current, value, context%path, result)
        if (allocated(result%error)) exit

        select case (value%tag)
        case (object_tag)
          if (allocated(node%object)) call evaluate_object(rules, node, value, context%path, result)
        case (array_tag)
          if (allocated(node%array)) call evaluate_array(rules, node, value, context%path, result)
        end select
        result%is_valid = .not.allocated(result%error)
        if (.not.result%is_valid) exit

        ! Only edges to schemas applied at this location can close a cycle.
        if (.not.allocated(node%reference) .and. .not.allocated(node%composition) .and. &
            .not.allocated(node%conditional) .and. .not.allocated(node%dependent_schemas)) exit
        if (.not.allocated(context%active)) allocate(context%active(rules%used), source=.false._flag_kind)
        context%active(current) = .true.

        ! All triggered schemas apply to this object at its current path.
        ! A dependency does not claim the trigger for additionalProperties.
        if (value%tag == object_tag .and. allocated(node%dependent_schemas)) then
          associate (map => node%dependent_schemas)
            do j=1,size(map%names)
              if (.not.value%mapped(map%names(j)%text)) cycle
              call evaluate_node(rules, map%children(j), value, context, result)
              if (.not.result%is_valid) exit
            end do
          end associate
          if (.not.result%is_valid) exit
        end if
        if (allocated(node%composition)) then
          call evaluate_composition(rules, node, value, context, result)
          if (.not.result%is_valid) exit
        end if
        if (allocated(node%conditional)) then
          call evaluate_conditional(rules, node%conditional, value, context, result)
          if (.not.result%is_valid) exit
        end if
        if (.not.allocated(node%reference)) exit
        if (context%active(node%reference%target)) then
          result%is_valid = .false.
          result%error = diagnostic('runtime', 'cycle', rules%resources(node%resource_id)%source, &
              node%pointer//'/$ref', context%path, 'Reference cycle at the same instance location')
          exit
        end if
        current = node%reference%target
      end associate
    end do

    ! Retrace this call's reference chain, leaving enclosing calls active.
    if (.not.allocated(context%active)) return
    previous = id
    do while (previous /= current)
      context%active(previous) = .false.
      previous = rules%nodes(previous)%reference%target
    end do
    context%active(current) = .false.

  end subroutine evaluate_node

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
    call evaluate_node(rules, cond%predicate, value, context, predicate)
    if (predicate%failed()) then
      result = predicate
      return
    end if
    branch = merge(cond%when_true, cond%when_false, predicate%is_valid)
    if (branch /= 0) call evaluate_node(rules, branch, value, context, result)

  end subroutine evaluate_conditional

  ! Evaluate the "allOf", "anyOf", "oneOf" and "not" keywords present
  ! in this schema node. Each applies its subschemas to the current input
  ! value. All keywords present must be satisfied. A runtime error aborts
  ! evaluation even if another branch matches or the error occurs under "not".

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
        if (.not.result%is_valid) return
      end do
      if (comp%negated == 0) return
      call evaluate_node(rules, comp%negated, value, context, branch)
      if (branch%is_valid) then
        result%is_valid = .false.
        result%error = diagnostic('invalid', 'not', source, node%pointer//'/not', context%path, &
            'The excluded schema matched')
      else if (branch%error%category /= 'invalid') then
        result = branch
      end if
    end associate

  end subroutine evaluate_composition

  ! Helper procedure for evaluate_composition.
  ! Evaluate one group of subschemas against the current input value.
  ! "allOf" requires every branch to match, "anyOf" at least one, and
  ! "oneOf" exactly one. Retain each branch result to explain a group
  ! failure. If multiple branches match under "oneOf", report which
  ! branches matched. A runtime error in any branch aborts evaluation.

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
        call evaluate_node(rules, ids(j), value, context, branches(j))
        if (branches(j)%is_valid) then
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
      result%is_valid = .false.
      result%error = diagnostic('invalid', key, rules%resources(node%resource_id)%source, &
          node%pointer//'/'//key, context%path, message)

      ! For an ambiguous oneOf the successful alternatives explain the
      ! failure. Report their locations instead of unrelated mismatches.
      if (k == one_of .and. matched > 1) then
        allocate(result%details(matched))
        count = 0
        do j=1, n
          if (.not.branches(j)%is_valid) cycle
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
        if (branches(j)%is_valid) cycle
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


  ! Check the boolean schema, type, numeric rules, equality and string
  ! length. Container-specific checks are handled by evaluate_object and
  ! evaluate_array. Leave the error unallocated on success.

  subroutine check_assertions(rules, id, value, path, result)

    type(graph), intent(in) :: rules
    integer, intent(in) :: id
    character(*), intent(in) :: path
    class(instance_view), intent(in) :: value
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
          if (.not.matches_type(value, node%allowed)) &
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
        if (value%tag == string_tag .and. allocated(node%string_length)) &
            call check_size(node%string_length, code_points(value%text), 'Length', &
                source, node%pointer, path, result)
      end associate
    end associate

  end subroutine check_assertions

  ! Helper function for check_assertions. Determine whether the instance
  ! value satisfies the "type" assertion. An integer also satisfies "number",
  ! and a real value with no fractional part also satisfies "integer".

  logical function matches_type(value, allowed)
    class(instance_view), intent(in) :: value
    logical, intent(in) :: allowed(:)

    matches_type = .false.
    select case (value%tag)
    case (number_tag)
      if (value%numeric%integral_storage) then
        matches_type = allowed(integer_id) .or. allowed(number_id)
      else
        associate (r => value%numeric%r)
          if (ieee_is_finite(r)) matches_type = allowed(number_id) .or. (allowed(integer_id) .and. r == aint(r))
        end associate
      end if
    case (bool_tag)
      matches_type = allowed(boolean_id)
    case (string_tag)
      matches_type = allowed(string_id)
    case (null_tag)
      matches_type = allowed(null_id)
    case (object_tag)
      matches_type = allowed(object_id)
    case (array_tag)
      matches_type = allowed(array_id)
    end select
  end function matches_type


  ! Helper function for check_assertions. Return the length of a UTF-8
  ! string in Unicode code points for "minLength" and "maxLength".
  !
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


  ! Shared helper for checking lower and upper bounds on string length,
  ! object member count, array element count and the number of elements
  ! matching a "contains" schema. The suffix identifies the keyword pair.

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

  ! For an object, check "required", "dependentRequired" and the limits
  ! on the number of members. Apply "propertyNames" to each member name
  ! and the matching schema under "properties" to its value. If the name
  ! is absent from "properties", use "additionalProperties" when present.
  ! evaluate_node handles "dependentSchemas" because its subschemas apply
  ! to the object as a whole.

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
        if (obj%property_names /= 0) then
          name%tag = string_tag
          name%text => key
          call evaluate_instance(rules, obj%property_names, name, path//token(key), member, result)
          if (allocated(result%error)) then
            result%error%message = result%error%message//' (property name)'
            return
          end if
        end if
        if (child /= 0) then
          item => it%value()
          call evaluate_instance(rules, child, item, path//token(key), member, result)
          if (allocated(result%error)) return
        end if
        count = count+1
        call it%next
      end do
      call check_size(obj%limits, count, 'Properties', source, node%pointer, path, result)
    end associate

  end subroutine evaluate_object

  ! For an array, check "uniqueItems" and the limits on the number of
  ! elements. Apply the schemas in "prefixItems" by position and "items"
  ! to any remaining elements. Independently, count all elements matching
  ! "contains", including those covered by "prefixItems". Check the count
  ! against "minContains" (default 1) and "maxContains" if specified.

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
        if (child /= 0 .or. arr%contains /= 0) item => it%value()
        if (child /= 0) then
          call evaluate_instance(rules, child, item, path//index_token(count), element, result)
          if (allocated(result%error)) return
        end if
        if (arr%contains /= 0) then
          ! A nonmatching item is ordinary. Only an evaluation failure
          ! prevents us from determining the number of matches.
          call evaluate_instance(rules, arr%contains, item, path//index_token(count), element, candidate)
          if (candidate%failed()) then
            result = candidate
            return
          end if
          if (candidate%is_valid) matched = matched+1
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
