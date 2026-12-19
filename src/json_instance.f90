! The built-in adapter provides the same operations required of an
! application adapter. A native iterator is cheap to copy on each traversal.
module json_instance

  use json
  use schema_instance
  implicit none
  private

  public :: json_view

  type, extends(instance_view) :: dom_view
    type(json_object_iterator) :: object
    type(json_array_iterator) :: array
  contains
    procedure :: begin
  end type

  type, extends(child_iterator) :: dom_iterator
    logical :: is_object
    type(json_object_iterator) :: object
    type(json_array_iterator) :: array
    type(dom_view) :: current
  contains
    procedure :: at_end
    procedure :: next
    procedure :: name
    procedure :: value => child_value
  end type

contains

  function json_view(value) result(view)
    class(json_value), target, intent(in) :: value
    type(dom_view) :: view

    select type (value)
    type is (json_object)
      view%tag = object_tag
      view%object = json_object_iterator(value)
    type is (json_array)
      view%tag = array_tag
      view%array = json_array_iterator(value)
    type is (json_integer)
      view%tag = number_tag
      view%numeric = number(integral_storage=.true., i=value%value)
    type is (json_real)
      view%tag = number_tag
      view%numeric = number(r=value%value)
    type is (json_boolean)
      view%tag = bool_tag
      view%boolean = value%value
    type is (json_string)
      view%tag = string_tag
      view%text => value%value
    type is (json_null)
      view%tag = null_tag
    end select
  end function json_view


  subroutine begin(this, it)
    class(dom_view), intent(in) :: this
    class(child_iterator), allocatable, intent(out) :: it

    allocate(dom_iterator :: it)
    select type (it)
    type is (dom_iterator)
      it%is_object = this%tag == object_tag
      it%object = this%object
      it%array = this%array
    end select
  end subroutine begin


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
    this%current = json_view(item)
    view => this%current
  end function child_value

end module json_instance
