! Numeric comparisons and owned JSON values for equality assertions.
module schema_operands
  use iso_fortran_env, only: int64, real64
  use json
  use schema_instance
  implicit none
  private
  public :: get_number, compare, operand, capture, equal, contains_value

  ! Entries are in preorder. The children of entry j occupy the half-open
  ! interval [j+1, after), so one index skips a complete nested value.
  type entry
    integer :: tag, after
    character(:), allocatable :: key, text
    logical :: boolean
    type(number) :: numeric
  end type

  ! All components have value semantics, including on compiled-schema assignment.
  type operand
    private
    type(entry), allocatable :: items(:)
  end type
contains
  logical function get_number(value,n)
    class(json_value), intent(in) :: value
    type(number), intent(out) :: n
    get_number = .true.
    select type(value)
    type is(json_integer)
      n%integral_storage = .true.
      n%i = value%value
    type is(json_real)
      n%r = value%value
    class default
      get_number = .false.
    end select
  end function

  ! Return the sign of a-b without subtracting or rounding large integers.
  integer function compare(a,b) result(order)
    type(number), intent(in) :: a,b
    if (a%integral_storage .and. b%integral_storage) then
      order = integer_order(a%i,b%i)
    else if (a%integral_storage) then
      order = mixed_order(a%i,b%r)
    else if (b%integral_storage) then
      order = -mixed_order(b%i,a%r)
    else
      order = 0
      if (a%r < b%r) order = -1
      if (a%r > b%r) order = 1
    end if
  end function

  integer function integer_order(a,b) result(order)
    integer(int64), intent(in) :: a,b
    order = 0
    if (a < b) order = -1
    if (a > b) order = 1
  end function

  integer function mixed_order(i,r) result(order)
    integer(int64), intent(in) :: i
    real(real64), intent(in) :: r
    real(real64), parameter :: limit = 2.0_real64**63

    ! Truncation is safe strictly inside these endpoints. Handle the
    ! asymmetric minimum separately on processors that represent it.
    if (r >= limit) then
      order = -1
    else if (r <= -limit) then
      order = 1
      if (r == -limit .and. i < -huge(i)) order = 0
    else
      order = integer_order(i,int(r,int64))
      if (order == 0 .and. r /= aint(r)) order = merge(-1,1,r > 0)
    end if
  end function

  subroutine capture(value,out)
    class(json_value), intent(in) :: value
    type(operand), intent(out) :: out
    integer :: next

    allocate(out%items(entry_count(value)))
    next = 1
    call store(value,out%items,next)
  end subroutine

  recursive integer function entry_count(value) result(n)
    class(json_value), intent(in) :: value
    type(json_object_iterator) :: obj
    type(json_array_iterator) :: arr

    n = 1
    select type(value)
    type is(json_object)
      obj = json_object_iterator(value)
      do while (.not.obj%at_end())
        n = n + entry_count(obj%value())
        call obj%next()
      end do
    type is(json_array)
      arr = json_array_iterator(value)
      do while (.not.arr%at_end())
        n = n + entry_count(arr%value())
        call arr%next()
      end do
    end select
  end function

  recursive subroutine store(value,items,next)
    class(json_value), intent(in) :: value
    type(entry), intent(inout) :: items(:)
    integer, intent(inout) :: next
    type(json_object_iterator) :: obj
    type(json_array_iterator) :: arr
    integer :: j

    j = next
    next = next+1
    select type(value)
    type is(json_object)
      items(j)%tag = object_tag
      obj = json_object_iterator(value)
      do while (.not.obj%at_end())
        items(next)%key = obj%name()
        call store(obj%value(),items,next)
        call obj%next()
      end do
    type is(json_array)
      items(j)%tag = array_tag
      arr = json_array_iterator(value)
      do while (.not.arr%at_end())
        call store(arr%value(),items,next)
        call arr%next()
      end do
    type is(json_boolean)
      items(j)%tag = bool_tag
      items(j)%boolean = value%value
    type is(json_null)
      items(j)%tag = null_tag
    type is(json_string)
      items(j)%tag = string_tag
      items(j)%text = value%value
    class default
      if (get_number(value,items(j)%numeric)) items(j)%tag = number_tag
    end select
    items(j)%after = next
  end subroutine

  logical function equal(value,expected)
    class(instance_view), intent(in) :: value
    type(operand), intent(in) :: expected
    equal = equal_entry(value,expected%items,1)
  end function

  logical function contains_value(choices,value)
    type(operand), intent(in) :: choices
    class(instance_view), intent(in) :: value
    integer :: j

    contains_value = .true.
    j = 2
    do while (j < choices%items(1)%after)
      if (equal_entry(value,choices%items,j)) return
      j = choices%items(j)%after
    end do
    contains_value = .false.
  end function

  logical function same_text(a,b)
    character(*), intent(in) :: a,b
    same_text = len(a) == len(b) .and. a == b
  end function

  recursive logical function equal_entry(value,items,j) result(ok)
    class(instance_view), intent(in) :: value
    type(entry), intent(in) :: items(:)
    integer, intent(in) :: j
    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item
    integer :: child,last,member
    character(:), allocatable :: key

    ok = .false.
    child = j+1
    last = items(j)%after
    if (value%tag /= items(j)%tag) return
    select case (value%tag)
    case (object_tag)
      call value%begin(it)
      ! Keys are unique. Advance child once per member to check cardinality,
      ! but search independently for each key because order is insignificant.
      do while (.not.it%at_end())
        if (child == last) return
        key = it%name()
        member = j+1
        do while (member < last)
          if (same_text(key,items(member)%key)) exit
          member = items(member)%after
        end do
        if (member == last) return
        item => it%value()
        if (.not.equal_entry(item,items,member)) return
        child = items(child)%after
        call it%next()
      end do
      ok = child == last
    case (array_tag)
      call value%begin(it)
      do while (.not.it%at_end())
        if (child == last) return
        item => it%value()
        if (.not.equal_entry(item,items,child)) return
        child = items(child)%after
        call it%next()
      end do
      ok = child == last
    case (bool_tag)
      ok = value%boolean .eqv. items(j)%boolean
    case (null_tag)
      ok = .true.
    case (string_tag)
      ok = same_text(value%text, items(j)%text)
    case (number_tag)
      ok = compare(value%numeric, items(j)%numeric) == 0
    end select
  end function equal_entry
end module
