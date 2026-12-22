! An application can provide an adapter using only the public interface.
module vector_adapter

  use iso_fortran_env, only: int64
  use schema_instance
  implicit none
  private
  public :: vector_instance

  type, extends(instance_view) :: vector_view
    integer, pointer :: data(:) => null()
  contains
    procedure :: begin
  end type

  type, extends(child_iterator) :: vector_iterator
    integer, pointer :: data(:)
    integer :: position = 1
    type(vector_view) :: current
  contains
    procedure :: at_end
    procedure :: next
    procedure :: name
    procedure :: value
  end type

contains

  function vector_instance(data) result(view)
    integer, target, intent(in) :: data(:)
    type(vector_view) :: view

    view%tag = array_tag
    view%data => data
  end function

  subroutine begin(this, it)
    class(vector_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(vector_iterator :: it)
    select type (it)
    type is (vector_iterator)
      it%data => this%data
      it%current%tag = number_tag
    end select
  end subroutine

  logical function at_end(this)
    class(vector_iterator), intent(in) :: this
    at_end = this%position > size(this%data)
  end function

  subroutine next(this)
    class(vector_iterator), intent(inout) :: this
    this%position = this%position + 1
  end subroutine

  function name(this) result(key)
    class(vector_iterator), intent(in) :: this
    character(:), allocatable :: key
    if (this%at_end()) error stop 'Iterator exhausted'
    key = ''  ! Array elements have no name.
  end function

  function value(this) result(view)
    class(vector_iterator), target, intent(inout) :: this
    class(instance_view), pointer :: view

    this%current%numeric = number(integral_storage=.true., i=int(this%data(this%position),int64))
    view => this%current
  end function

end module vector_adapter


program test_vector_adapter
  use json_schema
  use vector_adapter
  implicit none
  type(compiled_schema) :: schema
  type(schema_registry) :: registry
  character(:), allocatable :: error
  type(validation_result) :: result
  integer, target :: data(3) = [1,2,3]

  call registry%register('vector.json', &
      '{"allOf":[{"items":{"minimum":0}},{"const":[1,2,3]}]}', error)
  if (allocated(error)) error stop 1
  call schema%from_registry(registry, 'vector.json', error)
  if (allocated(error)) error stop 2

  call schema%validate(vector_instance(data), result)
  if (.not.result%valid()) error stop 3
  data(2) = -1
  call schema%validate(vector_instance(data), result)
  if (result%valid()) error stop 4
  if (result%failed() .or. index(result%message(),'instance#/1') == 0) error stop 5
  call registry%register('unique.json','{"uniqueItems":true}',error)
  if (allocated(error)) error stop 6
  call schema%from_registry(registry,'unique.json',error)
  if (allocated(error)) error stop 7
  call schema%validate(vector_instance(data),result)
  if (.not.result%valid()) error stop 8
  data(3) = data(2)
  call schema%validate(vector_instance(data),result)
  if (result%valid() .or. result%failed()) error stop 9
  if (index(result%message(),'indices 1 and 2') == 0) error stop 10
end program
