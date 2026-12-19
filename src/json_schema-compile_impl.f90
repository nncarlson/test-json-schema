! Compilation entry points, resource management and reference linking.
! All five entry points use a temporary graph so that a failure cannot
! publish a partially compiled schema or damage an existing registry.
submodule (json_schema) compile_impl

  use json, only: json_value, json_from_file, json_from_string, json_string
  use schema_uri, only: resolve_uri, file_uri, local_file, decode_fragment
  implicit none

  character(*), parameter :: dialect = 'https://json-schema.org/draft/2020-12/schema'

  ! The keyword compiler appends a schema and its descendants to the graph
  ! and returns the node index of the supplied schema.
  interface
    recursive module subroutine compile_node(value, builder, source, location, id, errmsg)
      class(json_value), intent(in) :: value
      type(graph), intent(inout) :: builder
      character(*), intent(in) :: source, location
      integer, intent(out) :: id
      character(:), allocatable, intent(out) :: errmsg
    end subroutine compile_node
  end interface

contains

  module procedure register_text

    class(json_value), allocatable :: document
    character(:), allocatable :: msg
    integer :: stat

    call json_from_string(text, document, stat, msg)
    if (stat /= 0) then
      errmsg = 'Error reading JSON from "'//uri//'": '//msg
      return
    end if
    call this%register_document(uri, document, errmsg)

  end procedure register_text


  module procedure register_document

    type(graph), allocatable :: builder
    character(:), allocatable :: base
    integer :: root

    call resolve_uri('memory:/', uri, base)
    if (.not.allocated(base)) then
      errmsg = compilation_error('schema/uri', uri, '', 'Invalid retrieval URI')
      return
    end if
    call start_graph(builder, this)
    call add_document(builder, document, uri, base, root, errmsg)
    if (.not.allocated(errmsg)) call move_alloc(builder, this%documents)

  end procedure register_document


  module procedure load

    class(json_value), allocatable :: document
    character(:), allocatable :: base

    call json_from_file(filename, document, errmsg)
    if (allocated(errmsg)) return
    call file_uri(filename, base)
    if (.not.allocated(base)) then
      errmsg = compilation_error('read/uri', filename, '', 'Cannot determine file URI')
      return
    end if
    call this%compile(document, errmsg, source=filename, base_uri=base, directory=directory)

  end procedure load


  module procedure compile

    type(graph), allocatable :: builder
    character(:), allocatable :: base, label
    integer :: root

    label = 'schema'
    if (present(source)) label = source
    if (present(base_uri)) then
      call resolve_uri('memory:/', base_uri, base)
      if (.not.allocated(base)) then
        errmsg = compilation_error('schema/uri', label, '', 'Invalid retrieval URI')
        return
      end if
    else
      base = 'memory:/'
    end if

    call start_graph(builder)
    call add_document(builder, document, label, base, root, errmsg)
    if (allocated(errmsg)) return
    builder%entry = root
    call resolve_references(builder, errmsg, directory)
    if (.not.allocated(errmsg)) call move_alloc(builder, this%rules)

  end procedure compile


  module procedure from_registry

    type(graph), allocatable :: builder
    character(:), allocatable :: base
    integer :: r

    call start_graph(builder, registry)
    call resolve_uri('memory:/', uri, base)
    r = 0
    if (allocated(base)) r = find_resource(builder, base)
    if (r == 0) then
      errmsg = compilation_error('reference/unregistered', uri, '', 'Unknown schema resource')
      return
    end if
    builder%entry = builder%resources(r)%root
    call resolve_references(builder, errmsg)
    if (.not.allocated(errmsg)) call move_alloc(builder, this%rules)

  end procedure from_registry


  ! Compilation returns a printable message at the point of failure.
  function compilation_error(code, source, path, detail) result(text)
    character(*), intent(in) :: code, source, path, detail
    character(:), allocatable :: text

    text = code//' '//source//'#'//path//' '//detail
  end function compilation_error


  subroutine start_graph(builder, registry)
    type(graph), allocatable, intent(out) :: builder
    type(schema_registry), optional, intent(in) :: registry
    if (present(registry)) then
      if (allocated(registry%documents)) then
        allocate(builder, source=registry%documents)
        return
      end if
    end if
    allocate(builder)
    allocate(builder%resources(0), builder%nodes(8))
  end subroutine


  subroutine add_document(builder, document, source, base, root, errmsg)
    type(graph), intent(inout) :: builder
    class(json_value), intent(in) :: document
    character(*), intent(in) :: source, base
    integer, intent(out) :: root
    character(:), allocatable, intent(out) :: errmsg
    integer :: first
    if (find_resource(builder, base) /= 0) then
      errmsg = compilation_error('reference/duplicate', source, '', 'Duplicate retrieval URI '//base)
      return
    end if
    first = size(builder%resources) + 1
    call append_resource(builder, source, base, builder%used+1, first)
    call compile_node(document, builder, source, '', root, errmsg)
    builder%scope = 0
  end subroutine


  integer function find_resource(builder, uri) result(r)
    type(graph), intent(in) :: builder
    character(*), intent(in) :: uri
    integer :: j
    r = 0
    do j=1, size(builder%resources)
      associate (res => builder%resources(j))
        if (res%uri == uri .or. res%retrieval == uri) then
          r = j
          return
        end if
      end associate
    end do
  end function

  ! Assign directly into the final slot. A derived type constructor inside
  ! an array constructor can leak temporary strings with GNU Fortran.
  subroutine append_resource(builder, source, uri, root, doc)
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, uri
    integer, intent(in) :: root, doc
    type(resource), allocatable :: resources(:)
    integer :: n
    n = size(builder%resources)
    allocate(resources(n+1))
    resources(:n) = builder%resources
    resources(n+1) = resource(source, dialect, uri, uri, root, doc)
    call move_alloc(resources, builder%resources)
    builder%scope = n+1
  end subroutine


  ! A root $id supplies the canonical URI while retaining the retrieval
  ! alias. A nested $id introduces another resource in the same document.

  subroutine identify(builder, value, source, location, id, errmsg)

    type(graph), intent(inout) :: builder
    class(json_value), intent(in) :: value
    character(*), intent(in) :: source, location
    integer, intent(in) :: id
    character(:), allocatable, intent(out) :: errmsg

    character(:), allocatable :: uri, text
    integer :: r, other, doc

    r = builder%scope
    select type (value)
    type is (json_string)
      text = value%value
      if (index(text,'#') == len(text) .and. len(text) > 0) text = text(:len(text)-1)
      call resolve_uri(builder%resources(r)%uri, text, uri)
    end select

    if (.not.allocated(uri)) then
      errmsg = compilation_error('schema/id', source, location//'/$id', &
          'Expected a URI without a nonempty fragment')
      return
    end if

    other = find_resource(builder, uri)
    if (other /= 0) then
      if (builder%resources(other)%root /= id) then
        errmsg = compilation_error('reference/duplicate', source, location//'/$id', &
            'Duplicate resource URI '//uri)
        return
      end if
    end if

    if (builder%resources(r)%root == id) then
      builder%resources(r)%uri = uri
    else
      doc = builder%resources(r)%document
      call append_resource(builder, source, uri, id, doc)
    end if

  end subroutine identify


  ! Resolve in two passes. First discover documents, allowing newly
  ! appended nodes to introduce more references. No associations into
  ! the growing arrays may survive a call to add_document.

  subroutine resolve_references(builder, errmsg, directory)

    type(graph), intent(inout) :: builder
    character(:), allocatable, intent(out) :: errmsg
    character(*), optional, intent(in) :: directory

    character(:), allocatable :: file, source, path, uri, ref, fragment
    class(json_value), allocatable :: document
    integer :: i, r, root, hash

    i = 0
    do while (i < builder%used)
      i = i+1
      if (.not.allocated(builder%nodes(i)%reference)) cycle
      r = builder%nodes(i)%resource_id
      source = builder%resources(r)%source
      path = builder%nodes(i)%pointer//'/$ref'
      ref = builder%nodes(i)%reference%text
      hash = index(ref, '#')
      if (hash == 0) hash = len(ref)+1
      call resolve_uri(builder%resources(r)%uri, ref(:hash-1), uri)
      if (.not.allocated(uri)) then
        errmsg = compilation_error('schema/reference', source, path, 'Invalid URI reference')
        return
      end if
      fragment = ''
      if (hash <= len(ref)) call decode_fragment(ref(hash+1:), fragment)
      if (.not.allocated(fragment)) then
        errmsg = compilation_error('schema/fragment', source, path, 'Invalid URI fragment in "$ref"')
        return
      end if
      builder%nodes(i)%reference%uri = uri
      builder%nodes(i)%reference%fragment = fragment
      if (find_resource(builder, uri) /= 0) cycle
      if (.not.present(directory)) cycle
      call local_file(uri, directory, file)
      if (.not.allocated(file)) cycle
      call json_from_file(file, document, errmsg)
      if (allocated(errmsg)) return
      call add_document(builder, document, file, uri, root, errmsg)
      if (allocated(errmsg)) return
    end do

    do i=1, builder%used
      associate (node => builder%nodes(i))
        if (.not.allocated(node%reference)) cycle
        associate (link => node%reference)
          link%target = find_target(builder, link%uri, link%fragment)
          if (link%target == 0) then
            source = builder%resources(node%resource_id)%source
            errmsg = compilation_error('reference/unresolved', source, node%pointer//'/$ref', &
                'No schema at "'//link%text//'" (resource '//link%uri//')')
            return
          end if
        end associate
      end associate
    end do

  end subroutine resolve_references

  ! JSON Pointers are relative to a resource root but node locations are
  ! relative to the containing document. Named anchors have narrower scope:
  ! they belong exclusively to the resource in which they were declared.

  integer function find_target(builder, uri, fragment) result(target)

    type(graph), intent(in) :: builder
    character(*), intent(in) :: uri, fragment

    character(:), allocatable :: path
    integer :: r, root, j

    target = 0
    r = find_resource(builder, uri)
    if (r == 0) return
    root = builder%resources(r)%root
    if (len(fragment) == 0) then
      target = root
    else if (index(fragment, '/') == 1) then
      path = builder%nodes(root)%pointer//fragment
      do j=1, builder%used
        associate (candidate => builder%nodes(j))
          if (builder%resources(candidate%resource_id)%document /= builder%resources(r)%document) cycle
          if (len(candidate%pointer) == len(path) .and. candidate%pointer == path) then
            target = j
            return
          end if
        end associate
      end do
    else
      do j=1, builder%used
        associate (candidate => builder%nodes(j))
          if (candidate%resource_id /= r .or. .not.allocated(candidate%anchor)) cycle
          if (len(candidate%anchor) == len(fragment) .and. candidate%anchor == fragment) then
            target = j
            return
          end if
        end associate
      end do
    end if

  end function find_target

end submodule compile_impl
