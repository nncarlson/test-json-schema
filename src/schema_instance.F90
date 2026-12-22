! Public interface between the evaluator and an application representation.
! Views borrow storage for one validation. Only the iterator changes position.
module schema_instance

  use iso_fortran_env, only: int64, real64
  implicit none
  private

  public :: instance_view, child_iterator, number
  public :: null_view, boolean_view, number_view, string_view
  public :: container_view, object_view, array_view

  ! Preserve the storage kind distinction for mixed integer/real comparisons.
  type number
    logical :: integral_storage = .false.
    integer(int64) :: i = 0
    real(real64) :: r = 0
  end type

  ! The dynamic type identifies the JSON category. The root view can
  ! check the entire input for representation errors before evaluation.
  type, abstract :: instance_view
  contains
    procedure :: check
  end type

  ! All adapters share these scalar views. Strings borrow the caller's
  ! storage, including trailing spaces, for the lifetime of the view.
  type, extends(instance_view) :: null_view
  end type

  type, extends(instance_view) :: boolean_view
    logical :: value = .false.
  end type

  type, extends(instance_view) :: number_view
    type(number) :: value
  end type

  type, extends(instance_view) :: string_view
    character(:), pointer :: value => null()
  end type

  ! Each traversal starts with an independent iterator. Adapters extend
  ! object_view or array_view to supply the underlying container storage.
  type, abstract, extends(instance_view) :: container_view
  contains
    procedure(begin), deferred :: begin
  end type

  type, abstract, extends(container_view) :: object_view
  contains
    procedure :: mapped
  end type

  type, abstract, extends(container_view) :: array_view
  end type

  ! The evaluator owns each iterator. The iterator lends its current
  ! value until next or destruction. Implementations may keep a reusable
  ! concrete child view inside the iterator, even for large arrays.
  type, abstract :: child_iterator
  contains
    procedure(at_end), deferred :: at_end
    procedure(next),   deferred :: next
    procedure(name),   deferred :: name
    procedure(value),  deferred :: value
  end type

  abstract interface
    subroutine begin(this, it)
      import container_view, child_iterator
      class(container_view), intent(in) :: this
      class(child_iterator), allocatable, intent(out) :: it
    end subroutine

    logical function at_end(this)
      import child_iterator
      class(child_iterator), intent(in) :: this
    end function

    subroutine next(this)
      import child_iterator
      class(child_iterator), intent(inout) :: this
    end subroutine

    ! Called for object members only. Preserve the exact key length.
    function name(this) result(key)
      import child_iterator
      class(child_iterator), intent(in) :: this
      character(:), allocatable :: key
    end function

    function value(this) result(view)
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

    select type (this)
    class is (null_view)
    class is (boolean_view)
    class is (number_view)
    class is (string_view)
      if (.not.associated(this%value)) errmsg = 'Missing string storage'
    class is (array_view)
    class is (object_view)
    class default
      errmsg = 'Invalid instance category'
    end select
  end subroutine check


  ! Adapters with indexed object access can override the linear search.
  logical function mapped(this, key)
    class(object_view), intent(in) :: this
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
