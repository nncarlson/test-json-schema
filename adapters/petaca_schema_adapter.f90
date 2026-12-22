! Optional adapter for validating a component's parameter list in place.
module petaca_schema_adapter

  use iso_fortran_env, only: int32, int64, real32, real64
  use ieee_arithmetic, only: ieee_is_finite
  use schema_instance
  use schema_paths, only: token, index_token
  use parameter_list_type, only: parameter_list, parameter_list_iterator
  implicit none
  private

  public :: petaca_instance

  integer, parameter :: list_object=1, vector=2, matrix=3

  ! A parameter list presents an object. Each traversal copies its
  ! initial iterator, sharing the list storage with the caller.
  type, extends(object_view) :: list_view
    type(parameter_list_iterator) :: first
  contains
    procedure :: begin => begin_list
    procedure :: check => check_view
  end type

  ! A matrix is an array of columns. Only one pointer is associated.
  type, extends(array_view) :: parameter_array
    class(*), pointer :: values(:) => null(), columns(:,:) => null()
  contains
    procedure :: begin => begin_array
  end type

  ! The iterator's position is independent of the child views it lends.
  ! The next child can have a different type without requiring allocation.
  type, extends(child_iterator) :: petaca_iterator
    integer :: source
    type(parameter_list_iterator) :: list
    type(parameter_array) :: data
    integer(int64) :: position = 1
    type(list_view) :: object
    type(parameter_array) :: array
    type(boolean_view) :: boolean
    type(number_view) :: numeric
    type(string_view) :: string
  contains
    procedure :: at_end
    procedure :: next
    procedure :: name
    procedure :: value => child_value
  end type

contains

  subroutine begin_list(this, it)
    class(list_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(petaca_iterator :: it)
    select type (it)
    type is (petaca_iterator)
      it%source = list_object
      it%list = this%first
    end select
  end subroutine begin_list


  subroutine begin_array(this, it)
    class(parameter_array), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(petaca_iterator :: it)
    select type (it)
    type is (petaca_iterator)
      it%source = merge(matrix, vector, associated(this%columns))
      it%data = this
    end select
  end subroutine begin_array


  subroutine check_view(this, errmsg)
    class(list_view), intent(in) :: this
    character(:), allocatable, intent(out) :: errmsg
    character(:), allocatable :: path

    call check_parameters(this, path)
    if (allocated(path)) errmsg = 'Unsupported parameter type or nonfinite number at #'//path
  end subroutine check_view


  logical function at_end(this)
    class(petaca_iterator), intent(in) :: this

    select case (this%source)
    case (list_object)
      at_end = this%list%at_end()
    case (vector)
      at_end = this%position > size(this%data%values, kind=int64)
    case (matrix)
      at_end = this%position > size(this%data%columns, 2, kind=int64)
    case default
      at_end = .true.
    end select
  end function at_end


  subroutine next(this)
    class(petaca_iterator), intent(inout) :: this

    select case (this%source)
    case (list_object)
      call this%list%next
    case (vector, matrix)
      this%position = this%position + 1
    end select
  end subroutine next


  function name(this) result(key)
    class(petaca_iterator), intent(in) :: this
    character(:), allocatable :: key

    key = this%list%name()
  end function name


  function child_value(this) result(view)
    class(petaca_iterator), target, intent(inout) :: this
    class(instance_view), pointer :: view

    type(parameter_list), pointer :: sublist
    class(*), pointer :: scalar, v(:), a2(:,:)

    ! An unsupported child returns a disassociated pointer during the
    ! representation check. Evaluation starts only after that check passes.
    nullify(view)
    select case (this%source)
    case (list_object)
      if (this%list%is_sublist()) then
        sublist => this%list%sublist()
        this%object = petaca_instance(sublist)
        view => this%object
      else if (this%list%is_scalar()) then
        scalar => this%list%scalar()
        view => scalar_view(this, scalar)
      else if (this%list%is_vector()) then
        v => this%list%vector()
        this%array%values => v
        nullify(this%array%columns)
        view => this%array
      else if (this%list%is_matrix()) then
        a2 => this%list%matrix()
        this%array%columns => a2
        nullify(this%array%values)
        view => this%array
      end if
    case (matrix)
      ! Petaca stores successive inner JSON arrays in successive columns.
      select type (a => this%data%columns)
      type is (character(*))
        this%array%values => a(:,this%position)
      class default
        this%array%values => a(:,this%position)
      end select
      view => this%array
    case (vector)
      ! Select character type before indexing. GNU Fortran can use a
      ! one-byte stride for elements of an unlimited polymorphic array.
      select type (a => this%data%values)
      type is (character(*))
        this%string%value => a(this%position)
        view => this%string
      class default
        view => scalar_view(this, a(this%position))
      end select
    end select
  end function child_value

  ! A program can insert non-JSON values even though the JSON reader cannot.
  ! Check representability before trying alternatives so an unsupported
  ! value cannot turn into an ordinary mismatch inside "not" or "anyOf".
  ! Form a path only on failure. The caller's sublist is the path root.
  recursive subroutine check_parameters(value, path)
    class(instance_view), intent(in) :: value
    character(:), allocatable, intent(out) :: path
    class(instance_view), pointer :: child
    type(petaca_iterator), target :: it
    integer(int64) :: i

    select type (value)
    class is (list_view)
      it%source = list_object
      it%list = value%first
    class is (parameter_array)
      it%source = merge(matrix, vector, associated(value%columns))
      it%data = value
      ! Integral, logical and character arrays require only a type check.
      ! Check real arrays in place, retaining JSON indices for nonfinite values.
      if (it%source == matrix) then
        select type (a => it%data%columns)
        type is (integer(int32))
          return
        type is (integer(int64))
          return
        type is (logical)
          return
        type is (character(*))
          return
        type is (real(real32))
          if (all(ieee_is_finite(a))) return
        type is (real(real64))
          if (all(ieee_is_finite(a))) return
        class default
          path = ''
          return
        end select
      else
        select type (a => it%data%values)
        type is (integer(int32))
          return
        type is (integer(int64))
          return
        type is (logical)
          return
        type is (character(*))
          return
        type is (real(real32))
          if (all(ieee_is_finite(a))) return
        type is (real(real64))
          if (all(ieee_is_finite(a))) return
        class default
          path = ''
          return
        end select
      end if
    class default
      return
    end select

    ! Examine individual children for lists and to locate a nonfinite
    ! element in an array. Only a failed check needs a JSON Pointer.
    i = 0
    do while (.not.it%at_end())
      child => it%value()
      if (associated(child)) then
        call check_parameters(child, path)
      else
        path = ''
      end if
      if (allocated(path)) then
        if (it%source == list_object) then
          path = token(it%name())//path
        else
          path = index_token(i)//path
        end if
        return
      end if
      i = i + 1
      call it%next
    end do
  end subroutine check_parameters


  function petaca_instance(list) result(view)
    class(parameter_list), intent(in) :: list
    type(list_view) :: view

    view%first = parameter_list_iterator(list)
  end function petaca_instance


  function scalar_view(this, value) result(view)
    class(petaca_iterator), target, intent(inout) :: this
    class(*), target, intent(in) :: value
    class(instance_view), pointer :: view

    nullify(view)
    select type (value)
    type is (integer(int32))
      view => this%numeric
      this%numeric%value = number(integral_storage=.true., i=int(value,int64))
    type is (integer(int64))
      view => this%numeric
      this%numeric%value = number(integral_storage=.true., i=value)
    type is (real(real32))
      if (.not.ieee_is_finite(value)) return
      view => this%numeric
      this%numeric%value = number(r=real(value,real64))
    type is (real(real64))
      if (.not.ieee_is_finite(value)) return
      view => this%numeric
      this%numeric%value = number(r=value)
    type is (logical)
      view => this%boolean
      this%boolean%value = value
    type is (character(*))
      view => this%string
      this%string%value => value
    end select
  end function scalar_view
end module petaca_schema_adapter
