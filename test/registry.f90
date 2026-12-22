program registry_test
  use json
  use json_schema
  implicit none
  type(compiled_schema) :: schema
  type(schema_registry) :: registry
  character(:), allocatable :: error
  type(validation_result) :: result
  class(json_value), allocatable :: doc
  character(:), allocatable :: msg
  integer :: stat

  ! Relative registration names share a virtual directory tree. Forward
  ! and mutual references must survive release of the original documents.
  call registry%register('models/main.json', &
    '{"type":"object","properties":{"value":{"$ref":"../core/value.json#number"}}}',error)
  if (allocated(error)) error stop 1
  call schema%from_registry(registry,'models/main.json',error)
  if (.not.allocated(error)) error stop 2
  if (index(error,'reference/unresolved') == 0) error stop 3
  call json_from_string('{"$anchor":"number","type":"integer","minimum":0}',doc,stat,msg)
  if (stat /= 0) error stop 4
  call registry%register('core/value.json',doc,error)
  if (allocated(error)) error stop 5
  deallocate(doc)
  call registry%register('other.json','{"$id":"core/value.json"}',error)
  if (.not.allocated(error)) error stop 6
  if (index(error,'reference/duplicate') == 0) error stop 7
  call registry%register('core/value.json','false',error)
  if (.not.allocated(error)) error stop 8
  call registry%register('broken.json','{',error)
  if (.not.allocated(error)) error stop 9
  if (index(error,'broken.json') == 0) error stop 10
  call schema%from_registry(registry,'models/main.json',error)
  if (allocated(error)) error stop 11
  call json_from_string('{"value":-1}',doc,stat,msg)
  if (stat /= 0) error stop 12
  call schema%validate(doc,result)
  if (result%valid()) error stop 13
  if (index(result%message(),'core/value.json#/minimum ') == 0) error stop 14
  if (index(result%message(),'instance#/value') /= 1) error stop 15

  call registry%register('https://example.org/a','{"items":{"$ref":"b"}}',error)
  if (allocated(error)) error stop 16
  call registry%register('https://example.org/b','{"type":"object","properties":{"a":{"$ref":"a"}}}',error)
  if (allocated(error)) error stop 17
  call json_from_string('{"$ref":"a"}',doc,stat,msg)
  if (stat /= 0) error stop 18
  ! A separate DOM compilation cannot consult the registry.
  call schema%compile(doc,error,base_uri='https://example.org/root')
  if (.not.allocated(error)) error stop 25
  if (index(error,'https://example.org/a') == 0) error stop 26
  call registry%register('https://example.org/root',doc,error)
  if (allocated(error)) error stop 27
  call schema%from_registry(registry,'https://example.org/root',error)
  if (allocated(error)) error stop 19
  registry = schema_registry()
  call json_from_string('[{"a":[{}]}]',doc,stat,msg)
  if (stat /= 0) error stop 20
  call schema%validate(doc,result)
  if (.not.result%valid()) error stop 21
  call json_from_string('[{"a":[false]}]',doc,stat,msg)
  if (stat /= 0) error stop 22
  call schema%validate(doc,result)
  if (result%valid()) error stop 23
  if (index(result%message(),'https://example.org/b#') == 0 .or. index(result%message(),'instance#/0/a/0') /= 1) error stop 24
  ! Registration copies both name lists and schema links. Dependencies
  ! must still work after the registry has been released.
  call registry%register('root', '{"dependentRequired":{"x":["y"]},'// &
      '"dependentSchemas":{"x":{"$ref":"positive"}}}', error)
  if (allocated(error)) error stop 28
  call registry%register('positive','{"properties":{"y":{"minimum":1}}}',error)
  if (allocated(error)) error stop 29
  call schema%from_registry(registry,'root',error)
  if (allocated(error)) error stop 30
  registry = schema_registry()
  call json_from_string('{"x":true}',doc,stat,msg)
  if (stat /= 0) error stop 31
  call schema%validate(doc,result)
  if (index(result%message(),'root#/dependentRequired/x ') == 0) error stop 32
  call json_from_string('{"x":true,"y":0}',doc,stat,msg)
  if (stat /= 0) error stop 33
  call schema%validate(doc,result)
  if (index(result%message(),'positive#/properties/y/minimum ') == 0) error stop 34
end program
