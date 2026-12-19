! Public interface between the evaluator and an application representation.
! Views borrow storage for one validation. Only the iterator changes position.
module schema_instance

  use iso_fortran_env, only: int64, real64
  implicit none
  private

  public :: instance_view, child_iterator, number
  public :: null_tag, bool_tag, number_tag, string_tag, array_tag, object_tag

  ! Preserve the storage kind distinction for mixed integer/real comparisons.
  type number
    logical :: integral_storage = .false.
    integer(int64) :: i = 0
    real(real64) :: r = 0
  end type

  integer, parameter :: null_tag=1, bool_tag=2, number_tag=3, string_tag=4, array_tag=5, object_tag=6

  ! A view supplies a JSON category and the corresponding scalar value.
  ! For objects and arrays, begin returns an independent iterator at the
  ! first child. A branch can therefore traverse a container repeatedly.
  type, abstract :: instance_view
    integer :: tag = 0
    logical :: boolean = .false.
    type(number) :: numeric
    character(:), pointer :: text => null()
  contains
    procedure(begin_children), deferred :: begin
    procedure :: mapped
    procedure :: check
  end type

  ! The evaluator owns each iterator. The iterator lends its current
  ! value until next or destruction. Implementations may keep a reusable
  ! concrete child view inside the iterator, even for large arrays.
  type, abstract :: child_iterator
  contains
    procedure(finished), deferred :: at_end
    procedure(advance), deferred :: next
    procedure(member_name), deferred :: name
    procedure(current_value), deferred :: value
  end type

  abstract interface
    subroutine begin_children(this, it)
      import instance_view, child_iterator
      class(instance_view), intent(in) :: this
      class(child_iterator), allocatable, intent(out) :: it
    end subroutine

    logical function finished(this)
      import child_iterator
      class(child_iterator), intent(in) :: this
    end function

    subroutine advance(this)
      import child_iterator
      class(child_iterator), intent(inout) :: this
    end subroutine

    ! Called for object members only. Preserve the exact key length.
    function member_name(this) result(key)
      import child_iterator
      class(child_iterator), intent(in) :: this
      character(:), allocatable :: key
    end function

    function current_value(this) result(view)
      import instance_view, child_iterator
      class(child_iterator), target, intent(inout) :: this
      class(instance_view), pointer :: view
    end function
  end interface

contains

  ! Optional representation check before any rule or alternative is tried.
  ! The default assumes the adapter presents a valid JSON instance.
  subroutine check(this, errmsg)
    class(instance_view), intent(in) :: this
    character(:), allocatable, intent(out) :: errmsg

    if (this%tag < null_tag .or. this%tag > object_tag) &
        errmsg = 'Invalid instance category'
  end subroutine check


  ! Adapters with indexed object access can override the linear search.
  logical function mapped(this, key)
    class(instance_view), intent(in) :: this
    character(*), intent(in) :: key
    class(child_iterator), allocatable :: it
    character(:), allocatable :: member

    mapped = .false.
    call this%begin(it)
    do while (.not.it%at_end())
      member = it%name()
      if (len(member) == len(key) .and. member == key) then
        mapped = .true.
        return
      end if
      call it%next
    end do
  end function mapped

end module schema_instance
