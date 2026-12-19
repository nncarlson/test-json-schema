! URI manipulation has no retrieval side effects. In particular a scheme
! such as https identifies a resource without selecting a network client.
module schema_uri
  use iso_c_binding, only: c_char,c_int,c_null_char
  implicit none
  private
  public :: resolve_uri, file_uri, local_file, decode_fragment, anchor_name

  character(*), parameter :: letters = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
  character(*), parameter :: digits = '0123456789'
  character(*), parameter :: unreserved = letters//digits//'-._~'
  character(*), parameter :: pchar = unreserved//"!$&'()*+,;=:@"
  character(*), parameter :: hex = digits//'ABCDEFabcdef'

  ! Delimiters are retained in scheme, authority and query to distinguish
  ! an absent component from an explicitly empty one.
  type components
    character(:), allocatable :: scheme,authority,path,query
  end type

  interface
    integer(c_int) function canonical(path,dir,out,n) bind(c,name='schema_canonical_file')
      import c_char,c_int
      character(kind=c_char), intent(in) :: path(*),dir(*)
      character(kind=c_char), intent(out) :: out(*)
      integer(c_int), value :: n
    end function
  end interface
contains
  logical function anchor_name(name)
    character(*), intent(in) :: name
    anchor_name = .false.
    if (len(name) == 0) return
    if (index(letters//'_',name(:1)) == 0) return
    anchor_name = verify(name,letters//digits//'_-.') == 0
  end function

  ! Decode only after separating URI components. Escaped slashes in a
  ! filename and JSON Pointer "~1" have different meanings.
  subroutine decode_fragment(text,decoded)
    character(*), intent(in) :: text
    character(:), allocatable, intent(out) :: decoded
    character(len(text)) :: buffer
    integer :: i,n,byte

    n = 0
    i = 1
    do while (i <= len(text))
      n = n+1
      if (text(i:i) == '%') then
        if (i+2 > len(text)) return
        if (verify(text(i+1:i+2),hex) /= 0) return
        read(text(i+1:i+2),'(z2)') byte
        buffer(n:n) = char(byte)
        i = i+3
      else
        if (index(pchar//'/?',text(i:i)) == 0) return
        buffer(n:n) = text(i:i)
        i = i+1
      end if
    end do
    decoded = buffer(:n)
  end subroutine

  subroutine split(text,c,ok)
    character(*), intent(in) :: text
    type(components), intent(out) :: c
    logical, intent(out) :: ok
    integer :: i,j,k,last
    character(:), allocatable :: host

    ok = .false.
    i = 1
    do while (i <= len(text))
      if (text(i:i) == '%') then
        if (i+2 > len(text)) return
        if (verify(text(i+1:i+2),hex) /= 0) return
        i = i+2
      else if (index(pchar//'/?[]',text(i:i)) == 0) then
        return
      end if
      i = i+1
    end do
    c%scheme = ''
    c%authority = ''
    c%query = ''
    last = len(text)
    j = index(text,'?')
    if (j > 0) then
      c%query = text(j:)
      last = j-1
    end if
    i = 1
    j = scan(text(:last),':/')
    if (j > 0) then
      if (text(j:j) == ':') then
        if (index(letters,text(1:1)) == 0) return
        if (verify(text(:j-1),letters//digits//'+-.') /= 0) return
        c%scheme = lowercase(text(:j))
        i = j+1
      end if
    end if
    if (index(text(i:last),'//') == 1) then
      j = index(text(i+2:last),'/')
      if (j == 0) then
        j = last+1
      else
        j = i+1+j
      end if
      k = i+1+index(text(i+2:j-1),'@',back=.true.)
      host = text(k+1:j-1)
      if (index(host,'[') == 1) then
        if (index(host,']') == 0) return
      end if
      if (c%scheme == 'http:' .or. c%scheme == 'https:') then
        if (len(host) == 0) return
      end if
      c%authority = text(i:k)//lowercase(host)
      i = j
    end if
    c%path = text(i:last)
    if (scan(c%path,'[]') /= 0) return
    ok = .true.
  end subroutine

  function lowercase(text) result(out)
    character(*), intent(in) :: text
    character(len(text)) :: out
    integer :: i
    out = text
    do i=1,len(text)
      if (text(i:i) >= 'A' .and. text(i:i) <= 'Z') out(i:i) = achar(iachar(text(i:i))+32)
    end do
  end function

  ! RFC 3986 path normalization preserves empty segments and trailing '/'.
  function remove_dots(path) result(out)
    character(*), intent(in) :: path
    character(:), allocatable :: out,part
    integer :: i,j,n

    out = ''
    i = 1
    n = len(path)
    do while (i <= n)
      j = index(path(i+1:),'/')
      if (j == 0) then
        j = n+1
      else
        j = i+j
      end if
      part = path(i:j-1)
      select case(part)
      case('/..')
        out = out(:max(0,index(out,'/',back=.true.)-1))
        if (j > n) out = out//'/'
      case('/.')
        if (j > n) out = out//'/'
      case('.','..')
        j = j+1
      case default
        out = out//part
      end select
      i = j
    end do
  end function

  ! Resolve a fragment-free URI reference against an absolute base.
  ! An unallocated result indicates invalid syntax or a missing base.
  subroutine resolve_uri(base,ref,uri)
    character(*), intent(in) :: base,ref
    character(:), allocatable, intent(out) :: uri
    type(components) :: b,r
    logical :: ok
    integer :: slash

    call split(ref,r,ok)
    if (.not.ok) return
    if (len(r%scheme) == 0) then
      call split(base,b,ok)
      if (.not.ok) return
      if (len(b%scheme) == 0) return
      r%scheme = b%scheme
      if (len(r%authority) == 0) then
        r%authority = b%authority
        if (len(r%path) == 0) then
          r%path = b%path
          if (len(r%query) == 0) r%query = b%query
        else if (index(r%path,'/') /= 1) then
          slash = index(b%path,'/',back=.true.)
          if (len(b%authority) > 0 .and. len(b%path) == 0) then
            r%path = '/'//r%path
          else
            r%path = b%path(:slash)//r%path
          end if
        end if
      end if
    end if
    uri = r%scheme//r%authority//remove_dots(r%path)//r%query
  end subroutine

  ! Obtain the retrieval URI of an explicitly supplied file.
  subroutine file_uri(path,uri)
    character(*), intent(in) :: path
    character(:), allocatable, intent(out) :: uri
    character(4096) :: full
    character(2) :: pair
    integer :: i,n
    if (index(path,c_null_char) /= 0) return
    n = canonical(trim(path)//c_null_char,c_null_char,full,len(full))
    if (n <= 0) return
    uri = 'file://'
    do i=1,n
      if (index(unreserved//'/',full(i:i)) > 0) then
        uri = uri//full(i:i)
      else
        write(pair,'(z2.2)') ichar(full(i:i))
        uri = uri//'%'//pair
      end if
    end do
  end subroutine

  ! Only local file URIs under the caller's directory are eligible.
  subroutine local_file(uri,directory,path)
    character(*), intent(in) :: uri,directory
    character(:), allocatable, intent(out) :: path
    character(:), allocatable :: raw
    character(4096) :: full
    integer :: n
    if (index(uri,'file:///') /= 1 .or. index(uri,'?') /= 0) return
    if (len_trim(directory) == 0 .or. index(directory,c_null_char) /= 0) return
    call decode_fragment(uri(8:),raw)
    if (.not.allocated(raw)) return
    if (index(raw,c_null_char) /= 0) return
    n = canonical(raw//c_null_char,trim(directory)//c_null_char,full,len(full))
    if (n <= 0) return
    ! Fortran OPEN ignores trailing blanks in the filename.
    if (full(n:n) /= " ") path = full(:n)
  end subroutine
end module
