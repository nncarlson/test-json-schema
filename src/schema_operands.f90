! Numeric comparisons and owned JSON values for equality assertions.
module schema_operands
  use iso_fortran_env, only: int64, real64
  use ieee_arithmetic, only: ieee_is_finite
  use json
  use schema_instance
  implicit none
  private
  public :: get_number, compare, operand, capture, equal, contains_value, find_duplicate
  public :: integer_factors, factor_integer, divisible

  ! A nonzero integer is odd * 2**twos. The odd factor fits in int64
  ! even when the original integer is stored as a very large binary64.
  type integer_factors
    integer(int64) :: odd = 0
    integer :: twos = 0
  end type

  ! Keep hash arithmetic within int64 even when multiplying two residues.
  integer(int64), parameter :: modulus = 2147483647_int64

  ! These tags belong to owned, homogeneous operand storage. Borrowed
  ! instance views identify their category by dynamic type.
  integer, parameter :: null_tag=1, bool_tag=2, number_tag=3, string_tag=4, array_tag=5, object_tag=6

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

  ! Extract the signed significand before converting a real to int64.
  ! Removing its trailing zero bits leaves a negative exponent exactly
  ! when the stored value has a fractional part.
  logical function factor_integer(n, factors) result(ok)
    type(number), intent(in) :: n
    type(integer_factors), intent(out) :: factors
    integer(int64) :: significand
    integer :: zeros

    ok = .false.
    if (n%integral_storage) then
      significand = n%i
    else
      if (.not.ieee_is_finite(n%r)) return
      significand = int(scale(fraction(n%r),digits(n%r)),int64)
      factors%twos = exponent(n%r) - digits(n%r)
    end if
    if (significand == 0) then
      factors%twos = 0
    else
      zeros = trailz(significand)
      factors%odd = shifta(significand,zeros)
      factors%twos = factors%twos + zeros
    end if
    ok = factors%twos >= 0
  end function factor_integer

  logical function divisible(n, divisor) result(ok)
    type(number), intent(in) :: n
    type(integer_factors), intent(in) :: divisor
    type(integer_factors) :: value

    ok = factor_integer(n,value)
    if (.not.ok .or. value%odd == 0) return
    ok = value%twos >= divisor%twos .and. mod(value%odd,divisor%odd) == 0
  end function divisible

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

  ! The compiler captures const and enum via a DOM view. During validation
  ! uniqueItems can use the same representation to check a possible duplicate.
  subroutine capture(value,out)
    class(instance_view), intent(in) :: value
    type(operand), intent(out) :: out
    integer :: next

    allocate(out%items(entry_count(value)))
    next = 1
    call store(value,out%items,next)
  end subroutine

  recursive integer function entry_count(value) result(n)
    class(instance_view), intent(in) :: value
    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item

    n = 1
    select type (value)
    class is (container_view)
      call value%begin(it)
    class default
      return
    end select
    do while (.not.it%at_end())
      item => it%value()
      n = n + entry_count(item)
      call it%next()
    end do
  end function

  recursive subroutine store(value,items,next)
    class(instance_view), intent(in) :: value
    type(entry), intent(inout) :: items(:)
    integer, intent(inout) :: next
    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item
    integer :: j

    j = next
    next = next+1
    select type (v => value)
    class is (null_view)
      items(j)%tag = null_tag
    class is (container_view)
      select type (v)
      class is (object_view)
        items(j)%tag = object_tag
      class is (array_view)
        items(j)%tag = array_tag
      end select
      call v%begin(it)
      do while (.not.it%at_end())
        if (items(j)%tag == object_tag) items(next)%key = it%name()
        item => it%value()
        call store(item,items,next)
        call it%next()
      end do
    class is (boolean_view)
      items(j)%tag = bool_tag
      items(j)%boolean = v%value
    class is (string_view)
      items(j)%tag = string_tag
      items(j)%text = v%value
    class is (number_view)
      items(j)%tag = number_tag
      items(j)%numeric = v%value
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
    select type (v => value)
    class is (object_view)
      if (items(j)%tag /= object_tag) return
      call v%begin(it)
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
    class is (array_view)
      if (items(j)%tag /= array_tag) return
      call v%begin(it)
      do while (.not.it%at_end())
        if (child == last) return
        item => it%value()
        if (.not.equal_entry(item,items,child)) return
        child = items(child)%after
        call it%next()
      end do
      ok = child == last
    class is (boolean_view)
      if (items(j)%tag /= bool_tag) return
      ok = v%value .eqv. items(j)%boolean
    class is (null_view)
      if (items(j)%tag /= null_tag) return
      ok = .true.
    class is (string_view)
      if (items(j)%tag /= string_tag) return
      ok = same_text(v%value, items(j)%text)
    class is (number_view)
      if (items(j)%tag /= number_tag) return
      ok = compare(v%value, items(j)%numeric) == 0
    end select
  end function equal_entry

  ! The iterator lends its current view only until it advances. Retain
  ! hashes and zero-based positions instead. Revisit a previous item only
  ! on a hash match and confirm equality with the const/enum comparison.
  subroutine find_duplicate(value, count, first, second)
    class(array_view), intent(in) :: value
    integer(int64), intent(in) :: count
    integer(int64), intent(out) :: first, second

    type slot
      integer(int64) :: hash, position
    end type
    type(slot), allocatable :: table(:)
    class(child_iterator), allocatable, target :: it, prior
    class(instance_view), pointer :: item, candidate
    type(operand) :: probe
    integer(int64) :: h, j, prior_index, capacity

    first = -1
    second = -1
    if (count < 2) return
    capacity = 2*count+1
    allocate(table(0:capacity-1))
    table%position = -1
    call value%begin(it)
    do second=0,count-1
      item => it%value()
      h = value_hash(item)
      j = mod(h,capacity)
      prior_index = -1
      do while (table(j)%position >= 0)
        if (table(j)%hash == h) then
          ! Linear probing with no deletions visits equal hashes in
          ! insertion order. One forward traversal handles all collisions.
          if (prior_index < 0) then
            call capture(item,probe)
            call value%begin(prior)
            prior_index = 0
          end if
          do while (prior_index < table(j)%position)
            call prior%next()
            prior_index = prior_index+1
          end do
          candidate => prior%value()
          if (equal(candidate,probe)) then
            first = table(j)%position
            return
          end if
        end if
        j = mod(j+1,capacity)
      end do
      table(j) = slot(h,second)
      call it%next()
    end do
    second = -1
  end subroutine find_duplicate


  ! Equal JSON values must hash alike. Array order matters, while an
  ! object's hash sums contributions from its name/value pairs in any order.
  recursive integer(int64) function value_hash(value) result(h)
    class(instance_view), intent(in) :: value
    class(child_iterator), allocatable, target :: it
    class(instance_view), pointer :: item
    integer(int64) :: part
    real(real64) :: r
    logical :: array

    select type (v => value)
    class is (null_view)
      h = null_tag
    class is (boolean_view)
      h = bool_tag
      if (v%value) h = h+1
    class is (number_view)
      h = number_tag
      ! Normalize mixed numeric storage and signed zero. Rounding large
      ! integers here is harmless because compare checks the original values.
      if (v%value%integral_storage) then
        r = real(v%value%i,real64)
      else
        r = v%value%r
      end if
      if (r /= 0) h = modulo(transfer(r,h),modulus)
    class is (string_view)
      h = text_hash(v%value)
    class is (container_view)
      select type (v)
      class is (array_view)
        array = .true.
      class default
        array = .false.
      end select
      h = merge(array_tag,object_tag,array)
      call v%begin(it)
      do while (.not.it%at_end())
        item => it%value()
        part = value_hash(item)
        if (array) then
          h = mod(65599*h+part,modulus)
        else
          h = mod(h+(text_hash(it%name())+1)*(part+1),modulus)
        end if
        call it%next()
      end do
    end select
  end function value_hash


  integer(int64) function text_hash(text) result(h)
    character(*), intent(in) :: text
    integer :: j

    h = string_tag
    do j=1,len(text)
      h = mod(257*h+ichar(text(j:j)),modulus)
    end do
  end function text_hash

end module
