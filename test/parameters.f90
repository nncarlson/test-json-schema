! Apply the same compiled rules to both readers' representations.
program parameter_test

  use iso_fortran_env, only: int32, int64, real32, real64
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan
  use json_schema
  use petaca_schema_adapter, only: petaca_instance
  use json, only: json_value, json_from_string
  use parameter_list_type, only: parameter_list
  use parameter_list_json, only: parameters_from_json_string
  implicit none

  type(compiled_schema) :: schema
  character(:), allocatable :: error
  type(validation_result) :: result
  type(parameter_list) :: input, values
  class(parameter_list), pointer :: mesh, axis
  character(:), allocatable :: msg, filename
  integer :: n, stat

  call compile('{"type":"object","properties":{"a":{"type":"array","minItems":2,"maxItems":2,'// &
      '"items":{"type":"array","minItems":3,"maxItems":3,"items":{"type":"integer","minimum":1}}}},'// &
      '"required":["a"],"additionalProperties":false}')
  call both('{"a":[[1,2,3],[4,5,6]]}', .true.)
  call both('{"a":[[1,2,3],[4,5,0]]}', .false., '/a/1/2', '/properties/a/items/items/minimum')
  call both('{"a":[[1,2],[3,4]]}', .false., '/a/0', '/properties/a/items/minItems')
  call both('{"a":[[1,2,3]],"b":true}', .false., '/a', '/properties/a/minItems')
  call both('{}', .false., '', '/required')

  call compile('{"const":{"s":"é ","flags":[false,true],"a":[[1,2],[3,4]],"sub":{"x":2.5}}}')
  call both('{"a":[[1,2],[3,4]],"sub":{"x":2.5},"s":"é ","flags":[false,true]}', .true.)
  call both('{"a":[[1,3],[2,4]],"sub":{"x":2.5},"s":"é ","flags":[false,true]}', .false., '', '/const')
  call compile('{"properties":{"x":{"enum":[[0,1],[2,3]]},"v":{"prefixItems":[true,{"const":"ok"}]}}}')
  call both('{"x":[0.0,1.0],"v":["no","ok"]}', .true.)
  call both('{"x":[1,2]}', .false., '/x', '/properties/x/enum')
  call both('{"v":["no","no"]}', .false., '/v/1', '/properties/v/prefixItems/1/const')

  call compile('{"properties":{"a/b~":{"items":{"$ref":"#/$defs/positive"}}},'// &
      '"$defs":{"positive":{"allOf":[{"type":"number"},{"exclusiveMinimum":0}]}}}')
  call both('{"a/b~":[1.5,2.5]}', .true.)
  call both('{"a/b~":[1.5,-2.5]}', .false., '/a~1b~0/1', '/$defs/positive/allOf')

  call compile('{"if":{"required":["x"]},"then":{"properties":{"x":{"minimum":1}}},'// &
      '"else":{"required":["y"]}}')
  call both('{"x":2}', .true.)
  call both('{"x":0}', .false., '/x', '/then/properties/x/minimum')
  call both('{"y":3}', .true.)
  call both('{}', .false., '', '/else/required')

  ! Both dependencies inspect the containing sublist when "start" exists.
  call compile('{"properties":{"range":{"dependentRequired":{"start":["end"]},'// &
      '"dependentSchemas":{"start":{"properties":{"end":{"minimum":1}}}}}}}')
  call both('{"range":{"end":0}}', .true.)
  call both('{"range":{"start":0,"end":2}}', .true.)
  call both('{"range":{"start":0}}', .false., '/range', '/properties/range/dependentRequired/start')
  call both('{"range":{"start":0,"end":0}}', .false., '/range/end', &
      '/properties/range/dependentSchemas/start/properties/end/minimum')

  call compile('{"properties":{"a":{"contains":{"minimum":2},"minContains":1,"maxContains":1}}}')
  call both('{"a":[1,2,0]}', .true.)
  call both('{"a":[0,1]}', .false., '/a', '/properties/a/minContains')
  call both('{"a":[2,3]}', .false., '/a', '/properties/a/maxContains')
  call compile('{"properties":{"a":{"contains":{"contains":{"const":2}}}}}')
  call both('{"a":[[1,0],[2,3]]}', .true.)
  call both('{"a":[[1,0],[3,4]]}', .false., '/a', '/properties/a/contains')

  call compile('{"properties":{"a":{"uniqueItems":true}}}')
  call both('{"a":["aa","ab","ac"]}', .true.)
  call both('{"a":["aa","ab","aa"]}', .false., '/a', '/properties/a/uniqueItems')
  call both('{"a":[[1,2],[2,1]]}', .true.)
  call both('{"a":[[1,2],[2,1],[1,2]]}', .false., '/a', '/properties/a/uniqueItems')

  call compile('{"properties":{"a":{"items":{"multipleOf":3.0}}}}')
  call both('{"a":[-6,0,9]}', .true.)
  call both('{"a":[-3.0,1.5]}', .false., '/a/1', '/properties/a/items/multipleOf')

  call compile('{"properties":{"materials":{"propertyNames":{"not":{"const":"VOID"}},'// &
      '"additionalProperties":{"type":"number"}}}}')
  call both('{"materials":{"Cu":1}}', .true.)
  call both('{"materials":{"Cu":1,"VOID":2}}', .false., '/materials/VOID', '/properties/materials/propertyNames/not')
  call both('{"materials":{"Cu":false}}', .false., '/materials/Cu', '/properties/materials/additionalProperties/type')

  ! Each new child replaces the previous array view, including its rank.
  call compile('{"const":{"v":[1,2],"m":[[3,4],[5,6]],"w":["a","b"],"s":{"x":false}}}')
  call both('{"v":[1,2],"m":[[3,4],[5,6]],"w":["a","b"],"s":{"x":false}}', .true.)

  ! Programmatic parameters include kinds outside the JSON reader's defaults.
  call values%set('large', 9007199254740993_int64)
  call values%set('short', [1_int32, 2_int32])
  call values%set('single', [1.5_real32, 2.0_real32])
  call values%set('labels', [character(3) :: 'a', 'abc'])
  call compile('{"properties":{"large":{"const":9007199254740993},"short":{"const":[1,2]},'// &
      '"single":{"const":[1.5,2]},"labels":{"items":{"minLength":3},"const":["a  ","abc"]}}}')
  call schema%validate(petaca_instance(values), result)
  if (.not.result%valid()) error stop 1

  call values%set('table', reshape([character(2) :: 'a1', 'a2', 'b1', 'b2'], [2,2]))
  call compile('{"properties":{"table":{"const":[["a1","a2"],["b1","b2"]]}}}')
  call schema%validate(petaca_instance(values), result)
  if (.not.result%valid()) error stop 17

  call compile('{"anyOf":[true,{"not":false}]}')
  call values%set('bad', reshape([0.0_real64, ieee_value(0.0_real64, ieee_quiet_nan)], [1,2]))
  call schema%validate(petaca_instance(values), result)
  if (result%valid()) error stop 18
  if (.not.result%failed() .or. index(result%message(),'#/bad/1/0') == 0) error stop 19
  call values%set('bad', reshape([0.0_real64], [1,1]))
  axis => values%sublist('sub')
  call axis%set('z/~', (1.0, 1.0))
  call schema%validate(petaca_instance(values), result)
  if (result%valid()) error stop 20
  if (.not.result%failed() .or. index(result%message(),'#/sub/z~1~0') == 0) error stop 21

  ! A component validates only its own sublist. No default is inserted.
  call get_command_argument(1, length=n)
  allocate(character(n) :: filename)
  call get_command_argument(1, filename)
  call schema%load(filename, error)
  deallocate(filename)
  if (allocated(error)) error stop 2
  call parameters_from_json_string('{"other":0,"mesh":{"x-axis":{"coarse-grid":[0,1],"intervals":[4]},'// &
      '"y-axis":{"coarse-grid":[0,1],"intervals":[4]}}}', input, stat, msg)
  if (stat /= 0) error stop 3
  mesh => input%sublist('mesh')
  call schema%validate(petaca_instance(mesh), result)
  if (.not.result%valid()) error stop 4
  if (mesh%count() /= 2 .or. mesh%is_parameter('element-type')) error stop 5
  axis => mesh%sublist('y-axis')
  call axis%set('intervals', [0])
  call schema%validate(petaca_instance(mesh), result)
  if (result%valid()) error stop 6
  if (index(result%message(),'instance#/y-axis/intervals/0') == 0) error stop 7
  call axis%set('intervals', [2])
  call schema%validate(petaca_instance(mesh), result)
  if (.not.result%valid() .or. len(result%message()) /= 0) error stop 8

contains

  subroutine compile(text)
    character(*), intent(in) :: text
    class(json_value), allocatable :: doc

    call json_from_string(text, doc, stat, msg)
    if (stat /= 0) error stop 9
    call schema%compile(doc,error,source='component')
    if (allocated(error)) error stop 10
  end subroutine compile


  subroutine both(text, valid, path, rule)
    character(*), intent(in) :: text
    logical, intent(in) :: valid
    character(*), optional, intent(in) :: path, rule
    type(parameter_list) :: list
    class(json_value), allocatable :: doc
    type(validation_result) :: expected

    call json_from_string(text, doc, stat, msg)
    if (stat /= 0) error stop 11
    call parameters_from_json_string(text, list, stat, msg)
    if (stat /= 0) error stop 12
    call schema%validate(doc, expected)
    call schema%validate(petaca_instance(list), result)
    if ((expected%valid() .neqv. valid) .or. (result%valid() .neqv. valid)) then
      print *, text, expected%valid(), result%valid()
      print *, result%message()
      error stop 13
    end if
    if (valid) return
    if (result%message() /= expected%message()) error stop 14
    if (index(result%message(),'component#'//rule//' ') == 0) error stop 15
    if (index(result%message(),'instance#'//path//new_line('a')) /= 1) error stop 16
  end subroutine both

end program parameter_test
