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

  ! A container stores its initial position. Each traversal copies this
  ! state, sharing the list or array storage with the caller.
  type cursor
    integer :: source = 0
    type(parameter_list_iterator) :: list
    class(*), pointer :: values(:) => null(), columns(:,:) => null()
    integer(int64) :: position = 1
  end type

  ! A zero tag denotes a parameter with no supported JSON representation.
  type, extends(instance_view) :: petaca_view
    type(cursor) :: children
  contains
    procedure :: begin
    procedure :: check => check_view
  end type

  type, extends(child_iterator) :: petaca_iterator
    type(cursor) :: state
    type(petaca_view) :: current
  contains
    procedure :: at_end
    procedure :: next
    procedure :: name
    procedure :: value => child_value
  end type

contains

  subroutine begin(this, it)
    class(petaca_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(petaca_iterator :: it)
    select type (it)
    type is (petaca_iterator)
      it%state = this%children
    end select
  end subroutine begin


  subroutine check_view(this, errmsg)
    class(petaca_view), intent(in) :: this
    character(:), allocatable, intent(out) :: errmsg
    character(:), allocatable :: path

    call check_parameters(this, path)
    if (allocated(path)) errmsg = 'Unsupported parameter type or nonfinite number at #'//path
  end subroutine check_view


  logical function at_end(this)
    class(petaca_iterator), intent(in) :: this

    select case (this%state%source)
    case (list_object)
      at_end = this%state%list%at_end()
    case (vector)
      at_end = this%state%position > size(this%state%values, kind=int64)
    case (matrix)
      at_end = this%state%position > size(this%state%columns, 2, kind=int64)
    case default
      at_end = .true.
    end select
  end function at_end


  subroutine next(this)
    class(petaca_iterator), intent(inout) :: this

    select case (this%state%source)
    case (list_object)
      call this%state%list%next
    case (vector, matrix)
      this%state%position = this%state%position + 1
    end select
  end subroutine next


  function name(this) result(key)
    class(petaca_iterator), intent(in) :: this
    character(:), allocatable :: key

    key = this%state%list%name()
  end function name


  function child_value(this) result(view)
    class(petaca_iterator), target, intent(inout) :: this
    class(instance_view), pointer :: view

    this%current = get_child(this%state)
    view => this%current
  end function child_value


  function get_child(this) result(view)
    type(cursor), intent(in) :: this
    type(petaca_view) :: view
    type(parameter_list), pointer :: sublist
    class(*), pointer :: scalar, v(:), a2(:,:)

    select case (this%source)
    case (list_object)
      if (this%list%is_sublist()) then
        sublist => this%list%sublist()
        view = petaca_instance(sublist)
      else if (this%list%is_scalar()) then
        scalar => this%list%scalar()
        view = scalar_view(scalar)
      else if (this%list%is_vector()) then
        view%tag = array_tag
        view%children%source = vector
        v => this%list%vector()
        view%children%values => v
      else if (this%list%is_matrix()) then
        view%tag = array_tag
        view%children%source = matrix
        a2 => this%list%matrix()
        view%children%columns => a2
      end if
    case (matrix)
      ! Petaca stores successive inner JSON arrays in successive columns.
      view%tag = array_tag
      view%children%source = vector
      select type (a => this%columns)
      type is (character(*))
        view%children%values => a(:,this%position)
      class default
        view%children%values => a(:,this%position)
      end select
    case (vector)
      ! Select character type before indexing. GNU Fortran can use a
      ! one-byte stride for elements of an unlimited polymorphic array.
      select type (a => this%values)
      type is (character(*))
        view%tag = string_tag
        view%text => a(this%position)
      class default
        view = scalar_view(a(this%position))
      end select
    end select
  end function get_child

  ! A program can insert non-JSON values even though the JSON reader cannot.
  ! Check representability before trying alternatives so an unsupported
  ! value cannot turn into an ordinary mismatch inside "not" or "anyOf".
  ! Form a path only on failure. The caller's sublist is the path root.
  recursive subroutine check_parameters(value, path)
    type(petaca_view), intent(in) :: value
    character(:), allocatable, intent(out) :: path
    type(petaca_view) :: child
    type(petaca_iterator) :: it
    integer(int64) :: i

    select case (value%tag)
    case (object_tag)
      it%state = value%children
      do while (.not.it%at_end())
        child = get_child(it%state)
        call check_parameters(child, path)
        if (allocated(path)) then
          path = token(it%name())//path
          return
        end if
        call it%next
      end do
    case (array_tag)
      it%state = value%children
      ! Integral, logical and character arrays require only a type check.
      ! Check real arrays in place, retaining JSON indices for nonfinite values.
      if (it%state%source == matrix) then
        select type (a => it%state%columns)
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
        select type (a => it%state%values)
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
      i = 0
      do while (.not.it%at_end())
        child = get_child(it%state)
        call check_parameters(child, path)
        if (allocated(path)) then
          path = index_token(i)//path
          return
        end if
        i = i + 1
        call it%next
      end do
    case (0)
      path = ''
    end select
  end subroutine check_parameters


  function petaca_instance(list) result(view)
    class(parameter_list), intent(in) :: list
    type(petaca_view) :: view

    view%tag = object_tag
    view%children%source = list_object
    view%children%list = parameter_list_iterator(list)
  end function petaca_instance


  function scalar_view(value) result(view)
    class(*), target, intent(in) :: value
    type(petaca_view) :: view

    select type (value)
    type is (integer(int32))
      view%tag = number_tag
      view%numeric = number(integral_storage=.true., i=int(value,int64))
    type is (integer(int64))
      view%tag = number_tag
      view%numeric = number(integral_storage=.true., i=value)
    type is (real(real32))
      if (.not.ieee_is_finite(value)) return
      view%tag = number_tag
      view%numeric = number(r=real(value,real64))
    type is (real(real64))
      if (.not.ieee_is_finite(value)) return
      view%tag = number_tag
      view%numeric = number(r=value)
    type is (logical)
      view%tag = bool_tag
      view%boolean = value
    type is (character(*))
      view%tag = string_tag
      view%text => value
    end select
  end function scalar_view
end module petaca_schema_adapter
