! In this example the entire DOM is a rank-one Fortran integer array.
! It represents a single JSON array whose children are all integers.
! For example, the vector [10, 20, 30] has three children at JSON
! Pointer locations /0, /1 and /2. There are no nested containers.
!
! The adapter uses only the public schema_instance interface. The root
! vector_view borrows the array, and each iterator reuses one number_view
! to present successive elements to the evaluator.
module vector_adapter

  use iso_fortran_env, only: int64
  use schema_instance
  implicit none
  private
  public :: vector_instance

  type, extends(array_view) :: vector_view
    integer, pointer :: data(:) => null()
  contains
    procedure :: begin
  end type

  type, extends(child_iterator) :: vector_iterator
    integer, pointer :: data(:)
    integer :: position = 1
    type(number_view) :: current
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

    view%data => data
  end function

  subroutine begin(this, it)
    class(vector_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(vector_iterator :: it)
    select type (it)
    type is (vector_iterator)
      it%data => this%data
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

    this%current%value = number(integral_storage=.true., i=int(this%data(this%position),int64))
    view => this%current
  end function

end module vector_adapter


program test_vector_adapter
  use json_schema
  use vector_adapter
  use schema_instance, only: string_view, null_view, boolean_view, number_view, number
  implicit none
  type(compiled_schema) :: schema
  type(schema_registry) :: registry
  character(:), allocatable :: error
  type(validation_result) :: result
  type(string_view) :: text
  character(2), target :: label = 'a '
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

  ! Scalars can be supplied directly without implementing an iterator.
  call registry%register('scalar.json','{"enum":[null,true,2,"a "]}',error)
  if (allocated(error)) error stop 11
  call schema%from_registry(registry,'scalar.json',error)
  if (allocated(error)) error stop 12
  call schema%validate(null_view(),result)
  if (.not.result%valid()) error stop 13
  call schema%validate(boolean_view(value=.true.),result)
  if (.not.result%valid()) error stop 14
  call schema%validate(number_view(value=number(r=2.0d0)),result)
  if (.not.result%valid()) error stop 15
  call schema%validate(text,result)
  if (.not.result%failed()) error stop 16
  text%value => label
  call schema%validate(text,result)
  if (.not.result%valid()) error stop 17
  label = 'ab'
  call schema%validate(text,result)
  if (result%valid() .or. result%failed()) error stop 18
end program
