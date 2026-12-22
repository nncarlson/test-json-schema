program lifetime
  use json
  use json_schema
  implicit none
  type(compiled_schema) :: schema,copy
  character(:), allocatable :: error
  type(validation_result) :: result, saved
  class(json_value), allocatable :: doc
  integer :: stat
  character(:), allocatable :: msg

  call json_from_string('{"type":["integer","null"]}',doc,stat,msg)
  if (stat /= 0) error stop 1
  call schema%compile(doc,error,source='memory')
  if (allocated(error)) error stop 2
  deallocate(doc)
  call schema%validate(json_boolean(.true.),result)
  if (result%valid()) error stop 3
  if (result%failed() .or. index(result%message(),'memory#/type ') == 0) error stop 4
  call schema%validate(json_integer(3),result)
  if (.not.result%valid() .or. result%failed() .or. len(result%message()) /= 0) error stop 5
  call schema%compile(json_null(),error,source='bad')
  if (.not.allocated(error)) error stop 6
  call schema%validate(json_integer(3),result)
  if (result%valid()) error stop 7
  if (.not.result%failed() .or. index(result%message(),'runtime/uncompiled') == 0) error stop 8

  call json_from_string('{"enum":[{},{"k":[1,"x"]}],"const":{"k":[1,"x"]}}',doc,stat,msg)
  if (stat /= 0) error stop 9
  call schema%compile(doc,error,source='nested')
  if (allocated(error)) error stop 10
  deallocate(doc)
  copy = schema
  call schema%compile(json_boolean(.false.),error,source='replacement')
  if (allocated(error)) error stop 11
  call json_from_string('{"k":[1.0,"x"]}',doc,stat,msg)
  if (stat /= 0) error stop 12
  call copy%validate(doc,result)
  if (.not.result%valid()) error stop 13
  call copy%validate(json_null(),result)
  if (result%valid() .or. index(result%message(),'invalid/const ') == 0) error stop 14
  call json_from_string('{"properties":{"a":{"prefixItems":[true],"items":{"type":"integer"}}},'// &
                        '"required":["a"],"additionalProperties":false}',doc,stat,msg)
  if (stat /= 0) error stop 15
  call schema%compile(doc,error,source='container')
  if (allocated(error)) error stop 16
  deallocate(doc)
  copy = schema
  call schema%compile(json_boolean(.false.),error,source='replacement')
  if (allocated(error)) error stop 17
  call json_from_string('{"a":[null,false]}',doc,stat,msg)
  if (stat /= 0) error stop 18
  call copy%validate(doc,result)
  if (result%valid()) error stop 19
  if (index(result%message(),'container#/properties/a/items/type ') == 0) error stop 20
  if (index(result%message('data'),'data#/a/1'//new_line('a')) /= 1) error stop 21
  call json_from_string('{"a":[null,1]}',doc,stat,msg)
  if (stat /= 0) error stop 22
  call copy%validate(doc,result)
  if (.not.result%valid() .or. result%failed() .or. len(result%message()) /= 0) error stop 23

  ! Copy a recursive graph and then fail to replace the original. Resolution
  ! failure must leave the original uncompiled and the copy independent.
  call json_from_string('{"$ref":"#/$defs/list","$defs":{"list":{"type":"array","items":{"$ref":"#"}}}}',doc,stat,msg)
  if (stat /= 0) error stop 24
  call schema%compile(doc,error,source='list')
  if (allocated(error)) error stop 25
  copy = schema
  call json_from_string('{"$ref":"#/missing"}',doc,stat,msg)
  if (stat /= 0) error stop 26
  call schema%compile(doc,error,source='broken')
  if (.not.allocated(error)) error stop 27
  if (index(error,'reference/unresolved broken#/$ref ') /= 1) error stop 28
  call schema%validate(doc,result)
  if (.not.result%failed() .or. index(result%message(),'runtime/uncompiled') == 0) error stop 29
  call json_from_string('[[[]],[]]',doc,stat,msg)
  if (stat /= 0) error stop 30
  call copy%validate(doc,result)
  if (.not.result%valid()) error stop 31
  call copy%validate(json_null(),result)
  if (result%valid()) error stop 32
  if (index(result%message(),'list#/$defs/list/type ') == 0) error stop 33
  ! Matching branches explain ambiguous oneOf failures. When none match,
  ! the caller needs the individual failures instead.
  call json_from_string('{"oneOf":[{"type":"number"},{"type":"integer"},{"type":"null"}]}',doc,stat,msg)
  if (stat /= 0) error stop 34
  call schema%compile(doc,error,source='alternatives')
  if (allocated(error)) error stop 35
  deallocate(doc)
  copy = schema
  call copy%validate(json_integer(2),result)
  if (result%valid() .or. result%failed()) error stop 36
  msg = result%message()
  if (index(msg,'match/oneOf alternatives#/oneOf/0 ') == 0) error stop 37
  if (index(msg,'match/oneOf alternatives#/oneOf/1 ') == 0 .or. index(msg,'/oneOf/2') /= 0) error stop 38
  call copy%validate(json_boolean(.true.),result)
  if (result%valid() .or. result%failed()) error stop 39
  msg = result%message()
  if (index(msg,'/oneOf/0/type ') == 0 .or. index(msg,'/oneOf/1/type ') == 0) error stop 40
  if (index(msg,'/oneOf/2/type ') == 0) error stop 41
  saved = result
  call copy%validate(json_null(),result)
  if (saved%message() /= msg .or. saved%failed()) error stop 45
  deallocate(msg)
  if (.not.result%valid() .or. result%failed() .or. len(result%message()) /= 0) error stop 42

  ! An anonymous DOM needs neither a source label nor a retrieval URI.
  call schema%compile(json_boolean(.true.),errmsg=error)
  if (allocated(error)) error stop 43
  call schema%validate(json_null(),result)
  if (.not.result%valid()) error stop 44

  ! The failed predicate and its branch details must stay out of the report.
  call json_from_string('{"if":{"anyOf":[false,false]},"then":true,"else":{"type":"string"}}',doc,stat,msg)
  if (stat /= 0) error stop 46
  call schema%compile(doc,error)
  if (allocated(error)) error stop 47
  copy = schema
  call copy%validate(json_integer(0),result)
  if (result%valid() .or. result%failed()) error stop 48
  msg = result%message()
  if (index(msg,'#/else/type ') == 0 .or. index(msg,'#/if') /= 0) error stop 49
  deallocate(msg)
end program
