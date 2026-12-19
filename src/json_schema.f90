module json_schema

  use iso_fortran_env, only: int64
  use ieee_arithmetic, only: ieee_is_finite
  use json
  use schema_uri
  use schema_paths
  use schema_operands
  use schema_instance
  use json_instance, only: json_view
  implicit none
  private

  public :: schema_registry, compiled_schema, validation_result

  character(*), parameter :: dialect = 'https://json-schema.org/draft/2020-12/schema'
  character(7), parameter :: names(*) = [character(7) :: 'array','boolean','integer','null','number','object','string']
  integer, parameter :: array_id=1, boolean_id=2, integer_id=3, null_id=4, number_id=5, object_id=6, string_id=7

  ! A diagnostic describes a single assertion, branch match or runtime
  ! failure. Only validation needs to retain these individual records.
  type diagnostic
    character(:), allocatable :: category, code, source, schema_pointer, instance_pointer, message
  end type

  ! Each validation owns its outcome. A false valid flag can mean either
  ! an invalid instance or an evaluation failure, distinguished by failed().
  type validation_result
    private
    logical, public :: valid = .false.
    type(diagnostic), allocatable :: error
    type(diagnostic), allocatable :: details(:)  ! composition branches in schema order
  contains
    procedure :: failed
    procedure :: message
  end type

  ! A schema resource is a schema with its own identity (explicitly
  ! declared by "$id") and dialect. Without "$id", the root schema
  ! takes its identity from the document's base URI.
  type resource
    character(:), allocatable :: source, dialect
    character(:), allocatable :: uri        ! canonical base for relative references
    character(:), allocatable :: retrieval  ! original lookup URI, possibly different from $id
    integer :: root  ! index into graph%nodes for the resource's top-level schema
    integer :: document  ! index into graph%resources for the containing document root
  end type

  ! Validation rules
  !
  ! Compilation translates keywords into data for the evaluator. Assertions
  ! test the current instance directly. Applicators identify other schemas
  ! to evaluate and determine which instance values they apply to.

  ! Each numeric assertion has its own slot. Inclusive and exclusive
  ! bounds can both be present, and a bound of zero is significant.
  integer, parameter :: minimum=1, maximum=2, exclusive_minimum=3, exclusive_maximum=4
  character(16), parameter :: bound_names(*) = [character(16) :: 'minimum','maximum','exclusiveMinimum','exclusiveMaximum']

  type numeric_rules
    logical :: present(4) = .false.
    type(number) :: bound(4)
    type(integer_factors), allocatable :: divisor  ! positive integer from "multipleOf"
  end type

  ! Size assertions count Unicode code points, object members or array elements.
  ! Each limit is allocated only when its keyword is present.
  type size_rules
    type(number), allocatable :: lower, upper
  end type

  ! Both "properties" and "dependentSchemas" map names(j) to children(j).
  ! The keyword determines whether the child sees a member or the whole object.
  type schema_map
    type(member_name), allocatable :: names(:)
    integer, allocatable :: children(:)  ! indices into graph%nodes
  end type

  ! Each entry of "dependentRequired" is a conditional list of names.
  ! Presence of the trigger alone activates it, regardless of its value.
  type required_dependency
    character(:), allocatable :: trigger
    type(member_name), allocatable :: required(:)
  end type

  type object_rules
    ! Assertions on the object. A required name need not occur in properties.
    type(size_rules) :: limits
    type(member_name), allocatable :: required(:)
    type(required_dependency), allocatable :: dependent_required(:)

    ! "propertyNames" applies a string schema to every member name,
    ! independently of the rules that apply to the corresponding value.
    integer :: property_names = 0  ! index into graph%nodes, 0 means keyword is absent

    ! Applicators on member values. additionalProperties applies to the
    ! members absent from the properties map.
    type(schema_map) :: properties
    integer :: additional = 0            ! index into graph%nodes, 0 means keyword is absent
  end type

  type array_rules
    ! Assertions on the array as a whole.
    logical :: unique_items = .false.
    type(size_rules) :: limits

    ! Applicators on elements. prefixItems maps JSON index j-1 to prefix(j).
    ! items applies after the prefix, or to every element if it is absent.
    integer, allocatable :: prefix(:)  ! indices into graph%nodes
    integer :: items = 0               ! index into graph%nodes, 0 means keyword is absent

    ! "contains" independently tests every element, including the prefix.
    ! Its limits count matches and apply only when "contains" is present.
    integer :: contains = 0  ! index into graph%nodes, 0 means keyword is absent
    type(size_rules) :: match_limits
  end type

  ! Composition applies several schemas to the same instance. A group
  ! selects how many branches must succeed. All three groups can coexist.
  integer, parameter :: all_of=1, any_of=2, one_of=3
  character(5), parameter :: group_names(*) = ['allOf','anyOf','oneOf']

  type branch_group
    integer, allocatable :: children(:)  ! indices into graph%nodes, in schema order
  end type

  type composition_rules
    type(branch_group) :: groups(size(group_names))
    integer :: negated = 0  ! index into graph%nodes, 0 means "not" is absent
  end type

  ! "if" selects a branch on this same instance. Only keywords in the
  ! same schema object participate. Compile even an isolated "then" or
  ! "else" because a reference can target either subschema directly.
  type conditional_rules
    integer :: predicate = 0   ! index into graph%nodes, 0 means "if" is absent
    integer :: when_true = 0   ! index into graph%nodes, 0 means "then" is absent
    integer :: when_false = 0  ! index into graph%nodes, 0 means "else" is absent
  end type

  ! A $ref applies another schema to the same instance. Keep the original
  ! URI reference for diagnostics and link to the shared target after
  ! compiling every node. Other rules on the referring node still apply.
  type reference_rule
    character(:), allocatable :: text
    character(:), allocatable :: uri, fragment  ! resolved resource URI and decoded fragment
    integer :: target = 0  ! index into graph%nodes, 0 until resolved
  end type

  ! Each node represents one schema, whether the root or a subschema.
  ! A boolean schema stores its entire verdict in truth. An object schema
  ! leaves truth unallocated and combines all applicable rules below.
  type schema_node
    ! Identity and location
    integer :: resource_id              ! index into graph%resources
    character(:), allocatable :: pointer ! JSON Pointer in the source document

    character(:), allocatable :: anchor  ! optional name local to this resource

    ! Rules that apply to any instance value
    logical, allocatable :: truth
    logical, allocatable :: allowed(:)   ! "type" membership indexed by the type IDs

    ! Numeric assertions
    type(numeric_rules), allocatable :: numeric

    ! Length assertions apply only to string instances.
    type(size_rules), allocatable :: string_length

    ! Equality assertions on arbitrary JSON values
    type(operand), allocatable :: constant, choices  ! "const" and "enum"

    ! Container rules apply only to instances of the corresponding type.
    ! A single schema can constrain both objects and arrays.
    type(object_rules), allocatable :: object
    type(array_rules), allocatable :: array

    ! Applicators on the current instance. Only dependentSchemas is
    ! restricted to objects. Its edges share the current cycle check.
    type(schema_map), allocatable :: dependent_schemas
    type(composition_rules), allocatable :: composition
    type(conditional_rules), allocatable :: conditional
    type(reference_rule), allocatable :: reference
  end type

  ! The graph owns the resources and nodes. Child indices remain stable
  ! when compilation grows the node array.
  type graph
    integer :: entry = 0  ! index into graph%nodes where validation starts
    integer :: scope = 0  ! current index into graph%resources during compilation
    integer :: used = 0
    type(resource), allocatable :: resources(:)
    type(schema_node), allocatable :: nodes(:)
  end type

  ! An offline collection of schema documents. Registration owns the
  ! translated nodes, so callers may release the input text or DOM.
  type schema_registry
    private
    type(graph), allocatable :: documents
  contains
    procedure, private :: register_text, register_document
    generic :: register => register_text, register_document
  end type

  ! Publish the graph only after successful compilation. Validation reads
  ! it without retaining any state from one instance to the next.
  type compiled_schema
    private
    type(graph), allocatable :: rules
  contains
    procedure :: from_registry
    procedure :: load
    procedure :: compile
    procedure, private :: validate_json, validate_view
    generic :: validate => validate_json, validate_view
  end type

  ! Evaluation depends on the compiled graph and a borrowed instance view.
  ! Keep its traversal and branch state out of the compilation procedures.
  interface
    module subroutine validate_view(this, value, result)
      class(compiled_schema), intent(in) :: this
      class(instance_view), intent(in) :: value
      type(validation_result), intent(out) :: result
    end subroutine
  end interface

contains

  ! Runtime failures prevent an answer to the validation question.
  logical function failed(this)
    class(validation_result), intent(in) :: this

    failed = .false.
    if (allocated(this%error)) failed = this%error%category == 'runtime'
  end function failed


  ! Include both locations for assertion failures. A caller can supply
  ! a filename or another label for the instance being validated.
  function message(this, instance) result(text)
    class(validation_result), intent(in) :: this
    character(*), optional, intent(in) :: instance
    character(:), allocatable :: text, label
    integer :: i

    text = ''
    if (.not.allocated(this%error)) return
    label = 'instance'
    if (present(instance)) label = instance
    text = format_diagnostic(this%error)
    if (allocated(this%details)) then
      do i=1,size(this%details)
        text = text//new_line('a')//'  '//format_diagnostic(this%details(i))
      end do
    end if

  contains

    function format_diagnostic(d) result(line)
      type(diagnostic), intent(in) :: d
      character(:), allocatable :: line

      line = d%category//'/'//d%code//' '
      if (allocated(d%source)) line = line//d%source//'#'//d%schema_pointer//' '
      line = line//d%message
      if (allocated(d%instance_pointer)) line = label//'#'//d%instance_pointer//new_line('a')//line
    end function format_diagnostic

  end function message


  ! Compilation returns a printable message at the point of failure.
  function compilation_error(code, source, path, detail) result(text)
    character(*), intent(in) :: code, source, path, detail
    character(:), allocatable :: text

    text = code//' '//source//'#'//path//' '//detail
  end function compilation_error


  ! Registration translates each document into owned nodes. Linking is
  ! deferred until compilation so documents can refer to one another in
  ! either registration order. Failed registration leaves the registry intact.

  subroutine register_text(this, uri, text, errmsg)
    class(schema_registry), intent(inout) :: this
    character(*), intent(in) :: uri, text
    character(:), allocatable, intent(out) :: errmsg
    class(json_value), allocatable :: document
    character(:), allocatable :: msg
    integer :: stat
    call json_from_string(text, document, stat, msg)
    if (stat /= 0) then
      errmsg = 'Error reading JSON from "'//uri//'": '//msg
      return
    end if
    call this%register_document(uri, document, errmsg)
  end subroutine

  subroutine register_document(this, uri, document, errmsg)
    class(schema_registry), intent(inout) :: this
    character(*), intent(in) :: uri
    class(json_value), intent(in) :: document
    character(:), allocatable, intent(out) :: errmsg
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
  end subroutine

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

  subroutine from_registry(this, registry, uri, errmsg)
    class(compiled_schema), intent(out) :: this
    type(schema_registry), intent(in) :: registry
    character(*), intent(in) :: uri
    character(:), allocatable, intent(out) :: errmsg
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
  end subroutine

  subroutine load(this, filename, errmsg, directory)
    class(compiled_schema), intent(out) :: this
    character(*), intent(in) :: filename
    character(:), allocatable, intent(out) :: errmsg
    character(*), optional, intent(in) :: directory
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
  end subroutine


  ! source labels diagnostics. Only base_uri participates in URI resolution.
  subroutine compile(this, document, errmsg, source, base_uri, directory)

    class(compiled_schema), intent(out) :: this
    class(json_value), intent(in) :: document
    character(:), allocatable, intent(out) :: errmsg
    character(*), optional, intent(in) :: source, base_uri, directory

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

  end subroutine compile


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


  subroutine set_anchor(node, value, source, path, errmsg)
    type(schema_node), intent(inout) :: node
    class(json_value), intent(in) :: value
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    select type (value)
    type is (json_string)
      if (anchor_name(value%value)) then
        node%anchor = value%value
        return
      end if
    end select
    errmsg = compilation_error('schema/anchor', source, path, 'Invalid anchor name')
  end subroutine

  recursive subroutine compile_node(value, builder, source, location, id, errmsg)

    class(json_value), intent(in) :: value
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, location
    integer, intent(out) :: id
    character(:), allocatable, intent(out) :: errmsg

    type(json_object_iterator) :: it
    character(:), allocatable :: key, path
    integer :: k, parent, child
    type(schema_node) :: node
    type(schema_node), allocatable :: larger(:)

    ! Reserve an identity before descent. Build locally because a child
    ! can grow the array and invalidate any association with an element.
    if (builder%used == size(builder%nodes)) then
      allocate(larger(2*builder%used))
      larger(:builder%used) = builder%nodes
      call move_alloc(larger, builder%nodes)
    end if
    id = builder%used + 1
    builder%used = id
    node%pointer = location
    parent = builder%scope
    node%resource_id = parent

    select type (value)
    type is (json_boolean)
      node%truth = value%value

    type is (json_object)
      ! Resource scope must be established before the dialect and children,
      ! regardless of the order in which the keywords were written.
      it = json_object_iterator(value)
      do while (.not.it%at_end())
        if (it%name()//'!' == '$id!') then
          call identify(builder, it%value(), source, location, id, errmsg)
          if (allocated(errmsg)) return
          node%resource_id = builder%scope
          exit
        end if
        call it%next()
      end do

      it = json_object_iterator(value)
      do while (.not.it%at_end())
        key = it%name()
        if (key//'!' == '$schema!') then
          if (id /= builder%resources(node%resource_id)%root) then
            errmsg = compilation_error('schema/dialect', source, location//'/$schema', &
                'Expected $schema at resource root')
            return
          end if
          select type (v => it%value())
          type is (json_string)
            if (v%value//'!' /= dialect//'!') &
                errmsg = compilation_error('unsupported/dialect', source, location//'/$schema', &
                    'Unsupported schema dialect')
          class default
            errmsg = compilation_error('schema/dialect', source, location//'/$schema', &
                'Expected a dialect URI string')
          end select
          if (allocated(errmsg)) return
        end if
        call it%next()
      end do

      it = json_object_iterator(value)
      do while (.not.it%at_end())
        key = it%name()
        path = node%pointer//token(key)
        ! Include a sentinel so Fortran blank padding cannot hide trailing spaces.
        select case (key//'!')
        case ('$schema!','$id!')
        case ('$anchor!')
          call set_anchor(node, it%value(), source, path, errmsg)
        case ('title!', 'description!', '$comment!')
          select type (v => it%value())
          type is (json_string)
          class default
            errmsg = compilation_error('schema/annotation', source, path, 'Expected a string')
          end select
        case ('allOf!', 'anyOf!', 'oneOf!')
          if (.not.allocated(node%composition)) allocate(node%composition)
          k = findloc(group_names, key, dim=1)
          call compile_list(it%value(), node%composition%groups(k)%children, &
              builder, source, path, key, errmsg)
        case ('not!')
          if (.not.allocated(node%composition)) allocate(node%composition)
          call compile_node(it%value(), builder, source, path, node%composition%negated, errmsg)
        case ('if!', 'then!', 'else!')
          call compile_node(it%value(), builder, source, path, child, errmsg)
          if (allocated(errmsg)) return
          if (.not.allocated(node%conditional)) allocate(node%conditional)
          select case (key)
          case ('if')
            node%conditional%predicate = child
          case ('then')
            node%conditional%when_true = child
          case ('else')
            node%conditional%when_false = child
          end select
        case ('$defs!')
          call compile_definitions(it%value(), builder, source, path, errmsg)
        case ('$ref!')
          select type (v => it%value())
          type is (json_string)
            allocate(node%reference)
            node%reference%text = v%value
          class default
            errmsg = compilation_error('schema/reference', source, path, &
                'Expected a URI reference string')
          end select
        case ('default!')
          ! Arbitrary instance data. No default insertion or annotation collection.
        case ('minimum!', 'maximum!', 'exclusiveMinimum!', 'exclusiveMaximum!')
          if (.not.allocated(node%numeric)) allocate(node%numeric)
          k = findloc(bound_names, key, dim=1)
          if (get_number(it%value(), node%numeric%bound(k))) then
            node%numeric%present(k) = .true.
          else
            errmsg = compilation_error('schema/bound', source, path, 'Expected a numeric bound')
          end if
        case ('multipleOf!')
          if (.not.allocated(node%numeric)) allocate(node%numeric)
          call compile_divisor(it%value(), node%numeric, source, path, errmsg)
        case ('minLength!', 'maxLength!')
          if (.not.allocated(node%string_length)) allocate(node%string_length)
          call compile_limit(it%value(), node%string_length, key, source, path, errmsg)
        case ('dependentSchemas!')
          allocate(node%dependent_schemas)
          call compile_schema_map(it%value(), node%dependent_schemas, builder, key, source, path, errmsg)
        case ('properties!', 'propertyNames!', 'required!', 'dependentRequired!', &
              'additionalProperties!', 'minProperties!', 'maxProperties!')
          if (.not.allocated(node%object)) allocate(node%object)
          call compile_object(key, it%value(), node%object, builder, source, path, errmsg)
        case ('items!', 'prefixItems!', 'minItems!', 'maxItems!', 'uniqueItems!', &
              'contains!', 'minContains!', 'maxContains!')
          if (.not.allocated(node%array)) allocate(node%array)
          call compile_array(key, it%value(), node%array, builder, source, path, errmsg)
        case ('const!')
          allocate(node%constant)
          call capture(json_view(it%value()), node%constant)
        case ('enum!')
          select type (v => it%value())
          type is (json_array)
            allocate(node%choices)
            call capture(json_view(v), node%choices)
          class default
            errmsg = compilation_error('schema/enum', source, path, &
                'Expected an array of possible values')
          end select
        case ('type!')
          allocate(node%allowed(size(names)), source=.false.)
          call compile_type(it%value(), node%allowed, source, path, errmsg)
        case default
          errmsg = compilation_error('unsupported/keyword', source, path, &
              'Unsupported keyword "'//key//'"')
        end select
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/form', source, node%pointer, &
          'Expected an object or boolean schema')
    end select

    builder%scope = parent
    if (allocated(errmsg)) return
    if (allocated(node%anchor)) then
      do k=1, builder%used
        if (.not.allocated(builder%nodes(k)%anchor)) cycle
        if (builder%nodes(k)%resource_id /= node%resource_id) cycle
        if (builder%nodes(k)%anchor == node%anchor) then
          errmsg = compilation_error('reference/duplicate', source, location//'/$anchor', &
              'Duplicate anchor '//node%anchor)
          return
        end if
      end do
    end if
    builder%nodes(id) = node

  end subroutine

  ! $defs reserves named subschemas for use by reference. The nodes are
  ! addressable by their pointers, so no evaluation rule is needed here.

  recursive subroutine compile_definitions(value, builder, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    type(json_object_iterator) :: it
    integer :: id
    select type (value)
    type is (json_object)
      it = json_object_iterator(value)
      do while (.not.it%at_end())
        call compile_node(it%value(), builder, source, path//token(it%name()), id, errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/definitions', source, path, 'Expected an object of schemas')
    end select
  end subroutine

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


  integer function array_size(value) result(n)
    type(json_array), intent(in) :: value
    type(json_array_iterator) :: it
    n = 0
    it = json_array_iterator(value)
    do while (.not.it%at_end())
      n = n+1
      call it%next
    end do
  end function

  ! Fractional divisors are valid JSON Schema but outside our integer subset.
  subroutine compile_divisor(value, rules, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(numeric_rules), intent(inout) :: rules
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg
    type(number) :: n
    type(integer_factors) :: divisor

    if (get_number(value,n)) then
      if (compare(n,number(integral_storage=.true., i=0_int64)) > 0) then
        if (factor_integer(n,divisor)) then
          rules%divisor = divisor
        else
          errmsg = compilation_error('unsupported/multipleOf', source, path, 'Only integer divisors are supported')
        end if
        return
      end if
    end if
    errmsg = compilation_error('schema/multipleOf', source, path, 'Expected a positive number')
  end subroutine compile_divisor


  subroutine compile_limit(value, limits, key, source, path, errmsg)

    class(json_value), intent(in) :: value
    type(size_rules), intent(inout) :: limits
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    type(number) :: n
    logical :: ok

    ok = get_number(value, n)
    if (ok) then
      if (n%integral_storage) then
        ok = n%i >= 0
      else
        ok = ieee_is_finite(n%r) .and. n%r >= 0 .and. n%r == aint(n%r)
      end if
    end if

    if (.not.ok) then
      errmsg = compilation_error('schema/size', source, path, 'Expected a nonnegative integer')
    else if (key(:3) == 'min') then
      limits%lower = n
    else
      limits%upper = n
    end if

  end subroutine compile_limit


  integer function object_size(value) result(n)
    type(json_object), intent(in) :: value
    type(json_object_iterator) :: it

    n = 0
    it = json_object_iterator(value)
    do while (.not.it%at_end())
      n = n+1
      call it%next
    end do
  end function object_size


  recursive subroutine compile_schema_map(value, map, builder, key, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(schema_map), intent(out) :: map
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    integer :: j, n
    type(json_object_iterator) :: it
    character(:), allocatable :: location

    select type (value)
    type is (json_object)
      n = object_size(value)
      allocate(map%names(n), map%children(n))
      it = json_object_iterator(value)
      do j=1,n
        map%names(j)%text = it%name()
        location = path//token(map%names(j)%text)
        call compile_node(it%value(), builder, source, location, map%children(j), errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an object of schemas')
    end select
  end subroutine compile_schema_map


  ! "required" and each entry of "dependentRequired" accept an array
  ! of distinct strings. An empty array imposes no requirements.
  subroutine compile_required(value, required, key, source, path, errmsg)
    class(json_value), intent(in) :: value
    type(member_name), allocatable, intent(out) :: required(:)
    character(*), intent(in) :: key, source, path
    character(:), allocatable, intent(out) :: errmsg

    type(json_array_iterator) :: it
    integer :: j
    character(:), allocatable :: location

    select type (value)
    type is (json_array)
      allocate(required(array_size(value)))
      it = json_array_iterator(value)
      do j=1,size(required)
        location = path//index_token(int(j-1,int64))
        select type (name => it%value())
        type is (json_string)
          if (lookup(required(:j-1), name%value) /= 0) then
            errmsg = compilation_error('schema/duplicate', source, location, 'Duplicate required name')
            return
          end if
          required(j)%text = name%value
        class default
          errmsg = compilation_error('schema/'//key, source, location, 'Expected a property name')
          return
        end select
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an array of names')
    end select
  end subroutine compile_required


  recursive subroutine compile_object(key, value, obj, builder, source, path, errmsg)

    character(*), intent(in) :: key, source, path
    class(json_value), intent(in) :: value
    type(object_rules), intent(inout) :: obj
    type(graph), intent(inout) :: builder
    character(:), allocatable, intent(out) :: errmsg

    integer :: j
    type(json_object_iterator) :: prop
    character(:), allocatable :: location

    select case (key)
    case ('properties')
      call compile_schema_map(value, obj%properties, builder, key, source, path, errmsg)

    case ('propertyNames')
      call compile_node(value, builder, source, path, obj%property_names, errmsg)

    case ('required')
      call compile_required(value, obj%required, key, source, path, errmsg)

    case ('dependentRequired')
      select type (value)
      type is (json_object)
        allocate(obj%dependent_required(object_size(value)))
        prop = json_object_iterator(value)
        do j=1,size(obj%dependent_required)
          associate (dep => obj%dependent_required(j))
            dep%trigger = prop%name()
            location = path//token(dep%trigger)
            call compile_required(prop%value(), dep%required, key, source, location, errmsg)
          end associate
          if (allocated(errmsg)) return
          call prop%next
        end do
      class default
        errmsg = compilation_error('schema/dependentRequired', source, path, 'Expected an object of name arrays')
      end select

    case ('additionalProperties')
      call compile_node(value, builder, source, path, obj%additional, errmsg)

    case default
      call compile_limit(value, obj%limits, key, source, path, errmsg)
    end select

  end subroutine compile_object

  ! prefixItems and the three composition groups all take nonempty arrays
  ! of schemas. Their different effects are determined during evaluation.

  recursive subroutine compile_list(value, children, builder, source, path, key, errmsg)

    class(json_value), intent(in) :: value
    integer, allocatable, intent(out) :: children(:)
    type(graph), intent(inout) :: builder
    character(*), intent(in) :: source, path, key
    character(:), allocatable, intent(out) :: errmsg
    type(json_array_iterator) :: it
    integer :: j

    select type (value)
    type is (json_array)
      allocate(children(array_size(value)))
      if (size(children) == 0) then
        errmsg = compilation_error('schema/empty', source, path, 'Expected at least one schema')
        return
      end if
      it = json_array_iterator(value)
      do j=1, size(children)
        call compile_node(it%value(), builder, source, path//index_token(int(j-1,int64)), &
            children(j), errmsg)
        if (allocated(errmsg)) return
        call it%next
      end do
    class default
      errmsg = compilation_error('schema/'//key, source, path, 'Expected an array of schemas')
    end select

  end subroutine compile_list


  recursive subroutine compile_array(key, value, arr, builder, source, path, errmsg)

    character(*), intent(in) :: key, source, path
    class(json_value), intent(in) :: value
    type(array_rules), intent(inout) :: arr
    type(graph), intent(inout) :: builder
    character(:), allocatable, intent(out) :: errmsg

    select case (key)
    case ('prefixItems')
      call compile_list(value, arr%prefix, builder, source, path, key, errmsg)
    case ('items')
      call compile_node(value, builder, source, path, arr%items, errmsg)
    case ('uniqueItems')
      select type (value)
      type is (json_boolean)
        arr%unique_items = value%value
      class default
        errmsg = compilation_error('schema/uniqueItems', source, path, 'Expected a boolean')
      end select
    case ('contains')
      call compile_node(value, builder, source, path, arr%contains, errmsg)
    case ('minContains','maxContains')
      call compile_limit(value, arr%match_limits, key, source, path, errmsg)
    case default
      call compile_limit(value, arr%limits, key, source, path, errmsg)
    end select

  end subroutine compile_array


  subroutine compile_type(value, allowed, source, path, errmsg)

    class(json_value), intent(in) :: value
    logical, intent(inout) :: allowed(:)
    character(*), intent(in) :: source, path
    character(:), allocatable, intent(out) :: errmsg

    type(json_array_iterator) :: it
    character(32) :: index
    integer :: i

    select type (value)
    type is (json_array)
      it = json_array_iterator(value)
      if (it%at_end()) errmsg = compilation_error('schema/empty', source, path, &
          'Expected at least one type')
      i = 0
      do while (.not.it%at_end())
        write(index, '(i0)') i
        call add_name(it%value(), path//'/'//trim(index))
        if (allocated(errmsg)) return
        i = i+1
        call it%next
      end do
    class default
      call add_name(value, path)
    end select

  contains

    subroutine add_name(item, location)
      class(json_value), intent(in) :: item
      character(*), intent(in) :: location
      integer :: j
      select type (item)
      type is (json_string)
        do j=1, size(names)
          if (len(item%value) == len_trim(names(j)) .and. item%value == names(j)) then
            if (allowed(j)) errmsg = compilation_error('schema/duplicate', source, location, &
                'Duplicate type name')
            allowed(j) = .true.
            return
          end if
        end do
      end select
      errmsg = compilation_error('schema/type_name', source, location, &
          'Expected a JSON Schema type name')
    end subroutine

  end subroutine compile_type


  subroutine validate_json(this, value, result)
    class(compiled_schema), intent(in) :: this
    class(json_value), target, intent(in) :: value
    type(validation_result), intent(out) :: result

    call validate_view(this, json_view(value), result)
  end subroutine validate_json

end module json_schema
