! Driver for cycle_benchmark.py. Parse and compile once outside the timed loop.
program cycle_benchmark
  use iso_fortran_env, only: real64
  use json, only: json_value, json_from_file
  use json_schema, only: compiled_schema, validation_result
  implicit none
  type(compiled_schema) :: schema
  type(validation_result) :: result
  class(json_value), allocatable :: input
  character(:), allocatable :: errmsg
  character(4096) :: filename, directory
  real(real64) :: start, finish
  integer :: i, n, sample, stat

  call get_command_argument(1, filename, status=stat)
  if (stat /= 0) error stop 'Expected schema filename'
  call get_command_argument(2, directory, status=stat)
  if (stat /= 0) error stop 'Expected schema directory'
  call schema%load(trim(filename), errmsg, trim(directory))
  if (allocated(errmsg)) error stop errmsg
  call json_from_file('input.json', input, errmsg)
  if (allocated(errmsg)) error stop errmsg

  call schema%validate(input, result)
  n = 1
  do sample=1,7
    do
      call cpu_time(start)
      do i=1,n
        call schema%validate(input, result)
      end do
      call cpu_time(finish)
      if (finish-start >= 0.04_real64) exit
      n = n*2
    end do
    print *, 1.e6_real64*(finish-start)/n
  end do
  if (result%valid()) then
    print '(a)', 'valid'
  else if (result%failed()) then
    print '(a)', result%message()
  else
    print '(a)', 'invalid'
  end if
end program
