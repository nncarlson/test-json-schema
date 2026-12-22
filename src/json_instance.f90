! The built-in adapter provides the same operations required of an
! application adapter. A native iterator is cheap to copy on each traversal.
module json_instance

  use json
  use schema_instance
  implicit none
  private

  public :: dom_views

  type, extends(object_view) :: dom_object
    type(json_object_iterator) :: first
  contains
    procedure :: begin => begin_object
  end type

  type, extends(array_view) :: dom_array
    type(json_array_iterator) :: first
  contains
    procedure :: begin => begin_array
  end type

  ! Reuse a slot for each possible dynamic type. A root evaluation owns
  ! its slots locally. Each iterator owns a separate set for its children.
  type :: dom_views
    private
    type(null_view) :: empty
    type(boolean_view) :: boolean
    type(number_view) :: numeric
    type(string_view) :: string
    type(dom_object) :: object
    type(dom_array) :: array
  contains
    procedure :: get
  end type

  type, extends(child_iterator) :: dom_iterator
    logical :: is_object
    type(json_object_iterator) :: object
    type(json_array_iterator) :: array
    type(dom_views) :: current
  contains
    procedure :: at_end
    procedure :: next
    procedure :: name
    procedure :: value => child_value
  end type

contains

  ! Both the slots and the DOM must outlive the returned pointer.
  function get(this, value) result(view)
    class(dom_views), target, intent(inout) :: this
    class(json_value), target, intent(in) :: value
    class(instance_view), pointer :: view

    select type (item => value)
    type is (json_object)
      this%object%first = json_object_iterator(item)
      view => this%object
    type is (json_array)
      this%array%first = json_array_iterator(item)
      view => this%array
    type is (json_integer)
      this%numeric%value = number(integral_storage=.true., i=item%value)
      view => this%numeric
    type is (json_real)
      this%numeric%value = number(r=item%value)
      view => this%numeric
    type is (json_boolean)
      this%boolean%value = item%value
      view => this%boolean
    type is (json_string)
      this%string%value => item%value
      view => this%string
    type is (json_null)
      view => this%empty
    class default
      nullify(view)
    end select
  end function get


  subroutine begin_object(this, it)
    class(dom_object), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(dom_iterator :: it)
    select type (it)
    type is (dom_iterator)
      it%is_object = .true.
      it%object = this%first
    end select
  end subroutine begin_object


  subroutine begin_array(this, it)
    class(dom_array), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(dom_iterator :: it)
    select type (it)
    type is (dom_iterator)
      it%is_object = .false.
      it%array = this%first
    end select
  end subroutine begin_array


  logical function at_end(this)
    class(dom_iterator), intent(in) :: this

    if (this%is_object) then
      at_end = this%object%at_end()
    else
      at_end = this%array%at_end()
    end if
  end function at_end


  subroutine next(this)
    class(dom_iterator), intent(inout) :: this

    if (this%is_object) then
      call this%object%next
    else
      call this%array%next
    end if
  end subroutine next


  function name(this) result(key)
    class(dom_iterator), intent(in) :: this
    character(:), allocatable :: key

    key = this%object%name()
  end function name


  function child_value(this) result(view)
    class(dom_iterator), target, intent(inout) :: this
    class(instance_view), pointer :: view
    class(json_value), pointer :: item

    if (this%is_object) then
      item => this%object%value()
    else
      item => this%array%value()
    end if
    view => this%current%get(item)
  end function child_value

end module json_instance
