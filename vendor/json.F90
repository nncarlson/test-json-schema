!!
!! JSON
!!
!! Data structures for representing arbitrary JSON documents and
!! procedures for instantiating such objects from JSON text.
!!
!! NB: THIS IS A WORK-IN-PROGRESS!
!!
!! Neil N. Carlson <neil.n.carlson@gmail.com>
!! September 2015
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!! Copyright (c) 2015 Neil N. Carlson
!!
!! Permission is hereby granted, free of charge, to any person obtaining a
!! copy of this software and associated documentation files (the "Software"),
!! to deal in the Software without restriction, including without limitation
!! the rights to use, copy, modify, merge, publish, distribute, sublicense,
!! and/or sell copies of the Software, and to permit persons to whom the
!! Software is furnished to do so, subject to the following conditions:
!!
!! The above copyright notice and this permission notice shall be included
!! in all copies or substantial portions of the Software.
!!
!! THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
!! IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
!! FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
!! THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
!! LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
!! FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
!! DEALINGS IN THE SOFTWARE.
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!! PROGRAMMING INTERFACE
!!
!!  Refer to http://www.json.org for a description of the JSON syntax.
!!
!!  The abstract type JSON_VALUE represents a JSON value.  An instance will
!!  have one of the following concrete dynamic types:
!!
!!    JSON_INTEGER storing a number written without a decimal point or exponent
!!    JSON_REAL storing a number written with a decimal point or exponent
!!    JSON_STRING storing a JSON string
!!    JSON_BOOLEAN storing the JSON literals true and false
!!    JSON_NULL representing the JSON literal null
!!    JSON_OBJECT storing a JSON object
!!    JSON_ARRAY storing a JSON array
!!
!!  The primitive types have a public component VALUE that stores the value.
!!  Its type is INTEGER for JSON_INTEGER, REAL for JSON_REAL, CHARACTER for
!!  JSON_STRING, and LOGICAL for JSON_BOOLEAN.  The content of the structure
!!  types are accessed via iterators objects.
!!
!!    TYPE(JSON_OBJECT), TARGET  :: VALUE
!!    TYPE(JSON_OBJECT_ITERATOR) :: ITER
!!    ITER = JSON_OBJECT_ITERATOR(VALUE)
!!    DO WHILE (.NOT.ITER%AT_END()) ! order of object members is insignificant
!!      ITER%NAME() returns the name of the pair
!!      ITER%VALUE() returns a CLASS(JSON_VALUE) pointer to the value of the pair
!!      CALL ITER%NEXT
!!    END DO
!!
!!    TYPE(JSON_ARRAY), TARGET  :: VALUE
!!    TYPE(JSON_ARRAY_ITERATOR) :: ITER
!!    ITER = JSON_ARRAY_ITERATOR(VALUE)
!!    DO WHILE (.NOT.ITER%AT_END()) ! order of ARRAY elements *is* significant
!!      ITER%VALUE() returns a CLASS(JSON_VALUE) pointer to the value of the element
!!      CALL ITER%NEXT
!!    END DO
!!
!!  The following procedures instantiate a CLASS(JSON_VALUE) variable by reading
!!  a JSON document from a string or an input unit opened for unformatted stream reading
!!
!!    CALL JSON_FROM_STRING (STRING, VALUE, STAT, ERRMSG)
!!    CALL JSON_FROM_STREAM (UNIT,   VALUE, STAT, ERRMSG)
!!      CHARACTER(*), INTENT(IN) :: STRING
!!      INTEGER, INTENT(IN) :: UNIT
!!      CLASS(JSON_VALUE), ALLOCATABLE, INTENT(OUT) :: VALUE
!!      INTEGER, INTENT(OUT) :: STAT
!!      CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: ERRMSG
!!
!! IMPLEMENTATION NOTES
!!
!!  (1) The fYAJL callbacks rely on the parser to check
!!  that the syntax of the input is valid.  This *greatly* simplifies the
!!  implementation of the callbacks.
!!
!!  (2) The construction of the JSON value involves a significant amount of
!!  data movement from one structure to another.  In the past, I would have
!!  used pointers to avoid copying of actual data, but here I've taken a
!!  different approach.  Since only one reference to a piece of data needs
!!  to exist at any time, I've used allocatable variables for such data and
!!  made use of the move_alloc intrinsic to hand off the data from one
!!  variable to another.
!!
!!  (3) There are cases where an allocatable CLASS(JSON_STRUCT) object needs
!!  to be passed to a procedure where the corresponding dummy argument is
!!  allocatable CLASS(JSON_VALUE).  If the dummy argument were not allocatable
!!  this is allowed since JSON_STRUCT is of CLASS(JSON_VALUE).  However,
!!  because it is allocatable and the procedure could in principle allocate
!!  anything of CLASS(JSON_VALUE), the actual argument must also be of that
!!  class.  This obstacle is finessed by using move_alloc to move the
!!  allocation of the CLASS(JSON_STRUCT) variable to a CLASS(JSON_VALUE)
!!  temporary variable, and passing that variable instead.
!!

module json

  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fyajl_parser_type, only: fyajl_parser, fyajl_callbacks, FYAJL_ALLOW_COMMENTS, FYAJL_STATUS_OK
  implicit none
  private

  public :: json_from_file, json_from_stream, json_from_string

  type, abstract, public :: json_value
  contains
    procedure(value_write), deferred :: write
  end type

  abstract interface
    subroutine value_write (this, unit)
      import json_value
      class(json_value), intent(in) :: this
      integer, intent(in) :: unit
    end subroutine
  end interface

  type, extends(json_value), public :: json_integer
    integer(int64) :: value
  contains
    procedure :: write => json_integer_write
  end type

  type, extends(json_value), public :: json_real
    real(real64) :: value
  contains
    procedure :: write => json_real_write
  end type

  type, extends(json_value), public :: json_boolean
    logical :: value
  contains
    procedure :: write => json_boolean_write
  end type

  type, extends(json_value), public :: json_string
    character(:), allocatable :: value
  contains
    procedure :: write => json_string_write
  end type

  type, extends(json_value), public :: json_null
  contains
    procedure :: write => json_null_write
  end type

  type, abstract, extends(json_value) :: json_struct
  end type

  type, extends(json_struct), public :: json_object
    private
    type(object_member), pointer :: first => null()
  contains
    procedure :: add => object_add_value
    procedure :: mapped => object_mapped
    procedure :: write => object_write
    final :: json_object_delete
  end type

  type :: object_member
    character(:), allocatable :: name
    class(json_value), allocatable :: value
    type(object_member), pointer :: prev => null(), next => null()
  contains
    final :: object_member_delete
  end type

  type, public :: json_object_iterator
    private
    type(object_member), pointer :: member => null()
  contains
    procedure :: next => obj_iter_next
    procedure :: at_end => obj_iter_at_end
    procedure :: name => obj_iter_name
    procedure :: value => obj_iter_value
  end type json_object_iterator

  !! Defined JSON_OBJECT_ITERATOR structure constructor
  interface json_object_iterator
    procedure json_object_begin
  end interface

  type, extends(json_struct), public :: json_array
    private
    type(array_element), pointer :: first => null(), last => null()
  contains
    procedure :: append => array_append_value
    procedure :: write => array_write
    final :: json_array_delete
  end type

  type :: array_element
    class(json_value), allocatable :: value
    type(array_element), pointer :: next => null()
  contains
    final :: array_element_delete
  end type

  type, public :: json_array_iterator
    private
    type(array_element), pointer :: element => null()
  contains
    procedure :: next => array_iter_next
    procedure :: at_end => array_iter_at_end
    procedure :: value => array_iter_value
  end type json_array_iterator

  !! Defined JSON_ARRAY_ITERATOR structure constructor
  interface json_array_iterator
    procedure json_array_begin
  end interface

  type :: struct_stack
   type(stack_element), pointer :: top => null()
  contains
    procedure :: push => struct_stack_push
    procedure :: pop  => struct_stack_pop
    final :: struct_stack_delete
  end type

  type :: stack_element
    character(:), allocatable :: pending_name
    class(json_struct), allocatable :: struct
    type(stack_element), pointer :: next => null()
  contains
    final :: stack_element_delete
  end type

  type, extends(fyajl_callbacks) :: json_builder
    type(struct_stack) :: stack
    class(json_value), allocatable :: result
  contains
    !! Callback procedures from the abstract base type
    procedure :: start_object
    procedure :: end_object
    procedure :: member_name
    procedure :: null_value
    procedure :: logical_value
    procedure :: integer_value
    procedure :: real_value
    procedure :: string_value
    procedure :: start_array
    procedure :: end_array
  end type

contains

  subroutine json_null_write (this, unit)
    class(json_null), intent(in) :: this
    integer, intent(in) :: unit
    write(unit,'("null")')
  end subroutine json_null_write

  subroutine json_boolean_write (this, unit)
    class(json_boolean), intent(in) :: this
    integer, intent(in) :: unit
    if (this%value) then
      write(unit,'("true")')
    else
      write(unit,'("false")')
    end if
  end subroutine json_boolean_write

  subroutine json_integer_write (this, unit)
    class(json_integer), intent(in) :: this
    integer, intent(in) :: unit
    write(unit,'(i0)') this%value
  end subroutine json_integer_write

  subroutine json_real_write (this, unit)
    class(json_real), intent(in) :: this
    integer, intent(in) :: unit
    write(unit,'(es13.5)') this%value  !FIXME: need proper format
  end subroutine json_real_write

  subroutine json_string_write (this, unit)
    class(json_string), intent(in) :: this
    integer, intent(in) :: unit
    write(unit,'(a)') '"' // this%value // '"'
  end subroutine json_string_write

!!!! JSON_OBJECT TYPE BOUND PROCEDURES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  !! Final subroutine for JSON_OBJECT objects.  This is recursive because the
  !! CLASS(JSON_VALUE) values in the object may themselves be JSON_OBJECT objects
  recursive subroutine json_object_delete (this)
    type(json_object), intent(inout) :: this
    if (associated(this%first)) deallocate(this%first)
  end subroutine json_object_delete

  !! Final subroutine for OBJECT_MEMBER objects.  This recursively follows the
  !! NEXT pointer.  When deallocating a linked list, only the root needs to be
  !! explicitly deallocated.  When the desire is to deallocate a single
  !! OBJECT_MEMBER object, first nullify the NEXT pointer to prevent the
  !! recursive finalization from deallocating more than it should.
  recursive subroutine object_member_delete (this)
    type(object_member), intent(inout) :: this
#ifdef FLANG_ISSUE237012
    ! Explicit deallocation releases allocatable components of the dynamic type.
    if (allocated(this%value)) deallocate(this%value)
#endif
    if (associated(this%next)) deallocate(this%next)
  end subroutine object_member_delete

  !! Returns true if a mapping for NAME exists; otherwise returns false.
  logical function object_mapped (this, name)
    class(json_object), intent(in) :: this
    character(*), intent(in) :: name
    object_mapped = associated(find_object_member(this, name))
  end function object_mapped

  !! Adds the (NAME, VALUE) pair to the object.
  !! If NAME is already mapped, its value is replaced by VALUE.
  subroutine object_add_value (this, name, value)
    class(json_object), intent(inout) :: this
    character(*), intent(in) :: name
    class(json_value), allocatable, intent(inout) :: value
    type(object_member), pointer :: member
    member => find_object_member(this, name)
    if (associated(member)) then
      deallocate(member%value)
      call move_alloc (value, member%value)
    else
      call append_object_member (this, new_object_member(name, value))
    end if
  end subroutine

  !! Returns a pointer to the OBJECT_MEMBER having the specified name,
  !! or a null pointer if none was found.
  function find_object_member (this, name) result (member)
    class(json_object), intent(in) :: this
    character(*), intent(in) :: name
    type(object_member), pointer :: member
    member => this%first
    do while (associated(member))
      if (len(member%name) == len(name) .and. member%name == name) exit
      member => member%next
    end do
  end function find_object_member

  !! Returns a pointer to a new initialized (but unlinked) OBJECT_MEMBER.
  function new_object_member (name, value) result (member)
    character(*), intent(in) :: name
    class(json_value), allocatable, intent(inout) :: value
    type(object_member), pointer :: member
    allocate(member)
    member%name = name
    call move_alloc (value, member%value)
  end function new_object_member

  !! Blindly links the given OBJECT_MEMBER (as made by NEW_OBJECT_MEMBER) to
  !! the end of the list; caller must ensure the name is not already mapped.
  subroutine append_object_member (this, member)
    class(json_object), intent(inout) :: this
    type(object_member), pointer, intent(in) :: member
    type(object_member), pointer :: last
    if (associated(this%first)) then
      last => this%first%prev
      last%next => member
      member%prev => last
      this%first%prev => member
    else
      member%prev => member
      this%first => member
    end if
  end subroutine append_object_member

  recursive subroutine object_write (this, unit)
    class(json_object), intent(in) :: this
    integer, intent(in) :: unit
    type(json_object_iterator) :: iter
    class(json_value), pointer :: value
    logical :: first
    write(unit,'("{")')
    iter = json_object_iterator(this)
    first = .true.
    do while (.not.iter%at_end())
      if (first) then
        first = .false.
      else
        write(unit,'(",")')
      end if
      write(unit,'(a)',advance='no') '"' // iter%name() // '":'
      value => iter%value()
      call value%write (unit)
      call iter%next
    end do
    write(unit,'("}")')
  end subroutine object_write

!!!! JSON_OBJECT_ITERATOR TYPE BOUND PROCEDURES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  function json_object_begin (object) result (iter)
    class(json_object), intent(in) :: object
    type(json_object_iterator) :: iter
    iter%member => object%first
  end function json_object_begin

  logical function obj_iter_at_end (this)
    class(json_object_iterator), intent(in) :: this
    obj_iter_at_end = .not.associated(this%member)
  end function obj_iter_at_end

  function obj_iter_name (this) result (name)
    class(json_object_iterator), intent(in) :: this
    character(:), allocatable :: name
    name = this%member%name
  end function obj_iter_name

  function obj_iter_value (this) result (value)
    class(json_object_iterator), intent(in) :: this
    class(json_value), pointer :: value
    value => this%member%value
  end function obj_iter_value

  subroutine obj_iter_next (this)
    class(json_object_iterator), intent(inout) :: this
    if(associated(this%member)) this%member => this%member%next
  end subroutine obj_iter_next


!!!! JSON_ARRAY TYPE BOUND PROCEDURES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  !! Final subroutine for JSON_ARRAY objects.  This is recursive because the
  !! CLASS(JSON_VALUE) values in the object may themselves be JSON_ARRAY
  !! or contain JSON_ARRAY objects.
  recursive subroutine json_array_delete (this)
    type(json_array), intent(inout) :: this
    if (associated(this%first)) deallocate(this%first)
  end subroutine json_array_delete

  !! Final subroutine for ARRAY_ELEMENT objects.  This recursively follows
  !! the NEXT pointer.  When deallocating a linked list, only the root needs
  !! to be explicitly deallocated.  When the desire is to deallocate a single
  !! ARRAY_ELEMENT object, first nullify the NEXT pointer to prevent the
  !! recursive finalization from deallocating more than it should.
  recursive subroutine array_element_delete (this)
    type(array_element), intent(inout) :: this
#ifdef FLANG_ISSUE237012
    if (allocated(this%value)) deallocate(this%value)
#endif
    if (associated(this%next)) deallocate(this%next)
  end subroutine array_element_delete

  !! Appends VALUE to the ordered list of array values.
  subroutine array_append_value (this, value)
    class(json_array), intent(inout) :: this
    class(json_value), allocatable, intent(inout) :: value
    type(array_element), pointer :: element
    allocate(element)
    call move_alloc (value, element%value)
    call append_array_element (this, element)
  end subroutine array_append_value

  !! Appends the given ARRAY_ELEMENT to the end of the list.
  subroutine append_array_element (this, element)
    class(json_array), intent(inout) :: this
    type(array_element), pointer, intent(in) :: element
    type(array_element), pointer :: last
    if (associated(this%last)) then
      last => this%last
      last%next => element
      this%last => element
    else
      this%first => element
      this%last  => element
    end if
  end subroutine append_array_element

  recursive subroutine array_write (this, unit)
    class(json_array), intent(in) :: this
    integer, intent(in) :: unit
    type(json_array_iterator) :: iter
    class(json_value), pointer :: value
    logical :: first
    write(unit,'("[")')
    iter = json_array_iterator(this)
    first = .true.
    do while (.not.iter%at_end())
      if (first) then
        first = .false.
      else
        write(unit,'(",")')
      end if
      value => iter%value()
      call value%write (unit)
      call iter%next
    end do
    write(unit,'("]")')
  end subroutine array_write

!!!! JSON_ARRAY_ITERATOR TYPE BOUND PROCEDURES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  function json_array_begin (array) result (iter)
    class(json_array), intent(in) :: array
    type(json_array_iterator) :: iter
    iter%element => array%first
  end function json_array_begin

  logical function array_iter_at_end (this)
    class(json_array_iterator), intent(in) :: this
    array_iter_at_end = .not.associated(this%element)
  end function array_iter_at_end

  function array_iter_value (this) result (value)
    class(json_array_iterator), intent(in) :: this
    class(json_value), pointer :: value
    value => this%element%value
  end function array_iter_value

  subroutine array_iter_next (this)
    class(json_array_iterator), intent(inout) :: this
    if(associated(this%element)) this%element => this%element%next
  end subroutine array_iter_next

!!!! STRUCT_STACK TYPE BOUND PROCEDURES !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  !! Final subroutine for STRUCT_STACK objects.
  subroutine struct_stack_delete (this)
    type(struct_stack), intent(inout) :: this
    if (associated(this%top)) deallocate(this%top)
  end subroutine struct_stack_delete

  !! Final subroutine for STRUCT_ELEMENT objects.  This recursively follows
  !! the NEXT pointer.  When deallocating a linked list, only the root needs
  !! to be explicitly deallocated.  When the desire is to deallocate a single
  !! STRUCT_ELEMENT object, first nullify the NEXT pointer to prevent the
  !! recursive finalization from deallocating more than it should.
  recursive subroutine stack_element_delete (this)
    type(stack_element), intent(inout) :: this
    if (associated(this%next)) deallocate(this%next)
  end subroutine stack_element_delete

  !! Push a newly opened container onto the stack.
  subroutine struct_stack_push (this, struct)
    class(struct_stack), intent(inout) :: this
    class(json_struct), allocatable, intent(inout) :: struct
    type(stack_element), pointer :: top
    allocate(top)
    call move_alloc (struct, top%struct)
    top%next => this%top
    this%top => top
  end subroutine struct_stack_push

  !! Pop a completed container off the stack.
  subroutine struct_stack_pop (this, struct)
    class(struct_stack), intent(inout) :: this
    class(json_struct), allocatable, intent(out) :: struct
    type(stack_element), pointer :: top
    if (associated(this%top)) then
      top => this%top
      call move_alloc (top%struct, struct)
      this%top => top%next
      top%next => null()
      deallocate(top)
    end if
  end subroutine struct_stack_pop

!!!! FYAJL PARSER CALLBACKS !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

  subroutine start_object (this, message)
    class(json_builder), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    class(json_struct), allocatable :: struct
    allocate(json_object :: struct)
    call this%stack%push (struct)
  end subroutine start_object

  subroutine end_object (this, message)
    class(json_builder), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    class(json_struct), allocatable :: value
    class(json_value), allocatable :: val
    call this%stack%pop (value)
    call move_alloc (value, val)  ! see Note 3
    call store_value (this, val)
  end subroutine end_object

  subroutine member_name (this, value, message)
    class(json_builder), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    type(stack_element), pointer :: top
    top => this%stack%top
    select type (object => top%struct)
    type is (json_object)
      if (object%mapped(value)) then
        message = 'object member with this name already exists'
        return
      end if
      top%pending_name = value
    end select
  end subroutine member_name

  subroutine start_array (this, message)
    class(json_builder), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    class(json_struct), allocatable :: struct
    allocate(json_array :: struct)
    call this%stack%push (struct)
  end subroutine start_array

  subroutine end_array (this, message)
    class(json_builder), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    class(json_struct), allocatable :: value
    class(json_value), allocatable :: val
    call this%stack%pop (value)
    call move_alloc (value, val)  ! see Note 3
    call store_value (this, val)
  end subroutine end_array

  subroutine null_value (this, message)
    class(json_builder), intent(inout) :: this
    character(:), allocatable, intent(out) :: message
    class(json_value), allocatable :: val
    val = json_null()
    call store_value (this, val)
  end subroutine null_value

  subroutine integer_value (this, value, message)
    class(json_builder), intent(inout) :: this
    integer(int64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    class(json_value), allocatable :: val
    val = json_integer(value)
    call store_value (this, val)
  end subroutine integer_value

  subroutine real_value (this, value, message)
    class(json_builder), intent(inout) :: this
    real(real64), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    class(json_value), allocatable :: val
    val = json_real(value)
    call store_value (this, val)
  end subroutine real_value

  subroutine logical_value (this, value, message)
    class(json_builder), intent(inout) :: this
    logical, intent(in) :: value
    character(:), allocatable, intent(out) :: message
    class(json_value), allocatable :: val
    val = json_boolean(value)
    call store_value (this, val)
  end subroutine logical_value

  subroutine string_value (this, value, message)
    class(json_builder), intent(inout) :: this
    character(*), intent(in) :: value
    character(:), allocatable, intent(out) :: message
    class(json_value), allocatable :: val
    ! Avoid a temporary string in polymorphic assignment.
    allocate(json_string :: val)
    select type (val)
    type is (json_string)
      val%value = value
    end select
    call store_value (this, val)
  end subroutine string_value

  !! This auxiliary procedure stores the passed json_value.  If an object or
  !! array is under construction, it is added to that structure; otherwise,
  !! the json_value is the final result from parsing.

  subroutine store_value (this, value)
    class(json_builder), intent(inout) :: this
    class(json_value), allocatable, intent(inout) :: value
    type(stack_element), pointer :: top
    type(object_member), pointer :: member
    top => this%stack%top
    if (.not.associated(top)) then
      call move_alloc (value, this%result)
      return
    end if

    select type (struct => top%struct)
    type is (json_object)
      ! MEMBER_NAME already checked this key. A nested value keeps it in the
      ! parent frame until the child closes.
      allocate(member)
#ifdef FLANG_ISSUE721
      member%name = top%pending_name
      deallocate(top%pending_name)
#else
      call move_alloc (top%pending_name, member%name)
#endif
      call move_alloc (value, member%value)
      call append_object_member (struct, member)
    type is (json_array)
      call struct%append (value)
    end select
  end subroutine store_value

  ! Read one JSON document. Leave errmsg unallocated on success.
  subroutine json_from_file (filename, value, errmsg)
    character(*), intent(in) :: filename
    class(json_value), allocatable, intent(out) :: value
    character(:), allocatable, intent(out) :: errmsg

    character(512) :: msg
    character(:), allocatable :: detail
    integer :: unit, stat

    open (newunit=unit, file=filename, status='old', action='read', access='stream', &
          form='unformatted', iostat=stat, iomsg=msg)
    if (stat /= 0) then
      errmsg = 'Unable to open "'//trim(filename)//'": '//trim(msg)
      return
    end if
    call json_from_stream (unit, value, stat, detail)
    close (unit)
    if (stat /= 0) errmsg = 'Error reading JSON from "'//trim(filename)//'": '//detail
  end subroutine json_from_file

  subroutine json_from_stream (unit, value, stat, errmsg, bufsize)
    integer, intent(in) :: unit
    class(json_value), allocatable, intent(out) :: value
    integer, intent(out) :: stat
    character(:), allocatable, intent(out) :: errmsg
    integer, intent(in), optional :: bufsize

    type(json_builder), target :: builder
    type(fyajl_parser) :: parser
    integer :: parse_stat

    ! Keep the optional argument for existing callers. fYAJL sizes its own buffer.
    if (present(bufsize)) then
      if (bufsize <= 0) then
        stat = -1
        errmsg = 'Stream buffer size must be positive'
        return
      end if
    end if

    call parser%init (builder, FYAJL_ALLOW_COMMENTS, parse_stat)
    if (parse_stat == FYAJL_STATUS_OK) call parser%parse_unit (unit, parse_stat)
    if (parse_stat == FYAJL_STATUS_OK) then
      stat = 0
      call move_alloc (builder%result, value)
    else
      stat = -1
      errmsg = parser%get_error()
    end if
  end subroutine json_from_stream

  subroutine json_from_string (string, value, stat, errmsg)
    character(*), intent(in) :: string
    class(json_value), allocatable, intent(out) :: value
    integer, intent(out) :: stat
    character(:), allocatable, intent(out) :: errmsg

    type(json_builder), target :: builder
    type(fyajl_parser) :: parser
    integer :: parse_stat

    call parser%init (builder)
    call parser%parse_string (string, parse_stat)
    if (parse_stat == FYAJL_STATUS_OK) then
      stat = 0
      call move_alloc (builder%result, value)
    else
      stat = -1
      errmsg = parser%get_error()
    end if
  end subroutine json_from_string

end module json
