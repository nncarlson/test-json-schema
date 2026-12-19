! Member names and JSON Pointer paths shared by compilation and evaluation.
module schema_paths

  use iso_fortran_env, only: int64
  implicit none
  private
  public :: member_name, lookup, token, index_token

  ! Preserve each name's exact length, including trailing spaces.
  type member_name
    character(:), allocatable :: text
  end type

contains

  ! Convert an object member name to a JSON Pointer segment (RFC 6901).
  ! Include the leading '/' and escape '~' as '~0' and '/' as '~1' so
  ! the result can be appended directly to the parent pointer.

  function token(name)
    character(*), intent(in) :: name
    character(:), allocatable :: token
    integer :: i, n
    character(2*len(name)+1) :: buffer
    buffer(1:1) = '/'
    n = 1
    do i=1, len(name)
      select case (name(i:i))
      case ('~','/')
        buffer(n+1:n+2) = merge('~0', '~1', name(i:i)=='~')
        n = n+2
      case default
        n = n+1
        buffer(n:n) = name(i:i)
      end select
    end do
    token = buffer(:n)
  end function


  function index_token(i) result(segment)
    integer(int64), intent(in) :: i
    character(:), allocatable :: segment
    character(32) :: buf
    write(buf,'(i0)') i
    segment = '/'//trim(buf)
  end function

  integer function lookup(names, key) result(pos)
    type(member_name), intent(in) :: names(:)
    character(*), intent(in) :: key
    integer :: j
    pos = 0
    do j=1, size(names)
      if (len(names(j)%text) /= len(key)) cycle
      if (names(j)%text == key) then
        pos = j
        return
      end if
    end do
  end function

end module schema_paths
