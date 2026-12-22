program validate
  use iso_fortran_env, only: error_unit
  use json_schema
  use json, only: json_value, json_from_file
  use schema_uri, only: file_uri
  implicit none
  type(compiled_schema) :: schema
  type(schema_registry) :: registry
  type(validation_result) :: result
  character(:), allocatable :: errmsg
  class(json_value), allocatable :: input
  character(:), allocatable :: filename,directory,uri
  integer :: i,first
  logical :: registered

  registered = .false.

  i = 1
  do while (i <= command_argument_count())
    filename = argument(i)
    select case(filename)
    case('--register')
      registered = .true.
      uri = argument(i+1)
      call json_from_file(argument(i+2),input,errmsg)
      if (.not.allocated(errmsg)) call registry%register(uri,input,errmsg)
      call check_error()
      i = i+3
    case('--schema-dir')
      directory = argument(i+1)
      i = i+2
    case('--')
      i = i+1
      exit
    case default
      exit
    end select
  end do
  if (i >= command_argument_count()) call usage()
  filename = argument(i)
  if (registered) then
    if (allocated(directory)) then
      write(error_unit,'(a)') 'Choose either --register or --schema-dir'
      stop 2
    end if
    ! The root is an explicit member of the same offline collection.
    call json_from_file(filename,input,errmsg)
    call check_error()
    call file_uri(filename,uri)
    if (.not.allocated(uri)) then
      errmsg = 'Cannot determine file URI for '//filename
      call check_error()
    end if
    call registry%register(uri,input,errmsg)
    call check_error()
    call schema%from_registry(registry,uri,errmsg)
  else
    call schema%load(filename,errmsg,directory)
  end if
  call check_error()
  first = i+1
  do i=first,command_argument_count()
    filename = argument(i)
    call json_from_file(filename,input,errmsg)
    call check_error()
    call schema%validate(input,result)
    if (.not.result%valid()) then
      write(error_unit,'(a)') result%message(filename)
      if (result%failed()) stop 2
      stop 1
    end if
  end do
contains
  subroutine usage()
    write(error_unit,'(a)') 'Usage: validate [--register URI FILE ... | --schema-dir DIR] SCHEMA INPUT [INPUT ...]'
    stop 2
  end subroutine

  function argument(index) result(arg)
    integer, intent(in) :: index
    character(:), allocatable :: arg
    integer :: n

    if (index > command_argument_count()) call usage()
    call get_command_argument(index,length=n)
    allocate(character(n) :: arg)
    call get_command_argument(index,arg)
  end function

  subroutine check_error()
    if (allocated(errmsg)) then
      write(error_unit,'(a)') errmsg
      stop 2
    end if
  end subroutine
end program
