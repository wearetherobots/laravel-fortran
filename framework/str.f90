! Laravel for FORTRAN — string utilities.
! Every string here is allocatable and deferred-length, because this is not 1957.
module fv_str
  implicit none
  private

  public :: str_t, str, lower, upper, replace_all, url_decode, html_escape, json_escape
  public :: starts_with, ends_with, split, env, base_path, read_file, write_file, pad

  type :: str_t
    character(len=:), allocatable :: s
  end type str_t

  interface str
    module procedure str_int, str_real
  end interface str

contains

  function str_int(i) result(s)
    integer, intent(in) :: i
    character(len=:), allocatable :: s
    character(len=32) :: buf
    write (buf, '(I0)') i
    s = trim(buf)
  end function str_int

  function str_real(x, fmt) result(s)
    real(8), intent(in) :: x
    character(len=*), intent(in), optional :: fmt
    character(len=:), allocatable :: s
    character(len=64) :: buf
    if (present(fmt)) then
      write (buf, '('//fmt//')') x
    else
      write (buf, '(F0.4)') x
    end if
    s = trim(adjustl(buf))
    ! F0.d omits the leading zero (".5"); JSON and humans both want "0.5".
    if (starts_with(s, '.')) s = '0'//s
    if (starts_with(s, '-.')) s = '-0'//s(2:)
  end function str_real

  pure function lower(s) result(r)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: r
    integer :: i, c
    r = s
    do i = 1, len(s)
      c = iachar(s(i:i))
      if (c >= 65 .and. c <= 90) r(i:i) = achar(c + 32)
    end do
  end function lower

  pure function upper(s) result(r)
    character(len=*), intent(in) :: s
    character(len=len(s)) :: r
    integer :: i, c
    r = s
    do i = 1, len(s)
      c = iachar(s(i:i))
      if (c >= 97 .and. c <= 122) r(i:i) = achar(c - 32)
    end do
  end function upper

  pure logical function starts_with(s, prefix)
    character(len=*), intent(in) :: s, prefix
    starts_with = .false.
    if (len(prefix) > len(s)) return
    starts_with = s(1:len(prefix)) == prefix
  end function starts_with

  pure logical function ends_with(s, suffix)
    character(len=*), intent(in) :: s, suffix
    ends_with = .false.
    if (len(suffix) > len(s)) return
    ends_with = s(len(s) - len(suffix) + 1:) == suffix
  end function ends_with

  function replace_all(s, old, new) result(r)
    character(len=*), intent(in) :: s, old, new
    character(len=:), allocatable :: r
    integer :: i, p
    r = ''
    if (len(old) == 0) then
      r = s
      return
    end if
    i = 1
    do
      p = index(s(i:), old)
      if (p == 0) then
        r = r//s(i:)
        exit
      end if
      r = r//s(i:i + p - 2)//new
      i = i + p - 1 + len(old)
      if (i > len(s)) exit
    end do
  end function replace_all

  !> Fixed-width field: truncate or pad with blanks. Column discipline since 1957.
  function pad(s, width) result(r)
    character(len=*), intent(in) :: s
    integer, intent(in) :: width
    character(len=width) :: r
    r = s
  end function pad

  function url_decode(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    integer :: i, code, ios
    r = ''
    i = 1
    do while (i <= len(s))
      if (s(i:i) == '+') then
        r = r//' '
        i = i + 1
      else if (s(i:i) == '%' .and. i + 2 <= len(s)) then
        read (s(i + 1:i + 2), '(Z2)', iostat=ios) code
        if (ios == 0) then
          r = r//achar(code)
        else
          r = r//s(i:i + 2)
        end if
        i = i + 3
      else
        r = r//s(i:i)
        i = i + 1
      end if
    end do
  end function url_decode

  function html_escape(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    integer :: i
    r = ''
    do i = 1, len(s)
      select case (s(i:i))
      case ('&'); r = r//'&amp;'
      case ('<'); r = r//'&lt;'
      case ('>'); r = r//'&gt;'
      case ('"'); r = r//'&quot;'
      case ("'"); r = r//'&#39;'
      case default; r = r//s(i:i)
      end select
    end do
  end function html_escape

  function json_escape(s) result(r)
    character(len=*), intent(in) :: s
    character(len=:), allocatable :: r
    integer :: i
    r = ''
    do i = 1, len(s)
      select case (s(i:i))
      case ('"'); r = r//'\"'
      case ('\'); r = r//'\\'
      case (achar(10)); r = r//'\n'
      case (achar(13)); r = r//'\r'
      case (achar(9)); r = r//'\t'
      case default; r = r//s(i:i)
      end select
    end do
  end function json_escape

  !> Split on a delimiter, skipping empty pieces.
  function split(s, delim) result(parts)
    character(len=*), intent(in) :: s
    character(len=1), intent(in) :: delim
    type(str_t), allocatable :: parts(:)
    integer :: i, start
    allocate (parts(0))
    start = 1
    do i = 1, len(s) + 1
      if (i > len(s)) then
        if (i > start) call push(parts, s(start:i - 1))
      else if (s(i:i) == delim) then
        if (i > start) call push(parts, s(start:i - 1))
        start = i + 1
      end if
    end do
  end function split

  !> Grow by moving allocations; array constructors with deferred-length components are a
  !> known way to lose data in some gfortran versions.
  subroutine push(list, piece)
    type(str_t), allocatable, intent(inout) :: list(:)
    character(len=*), intent(in) :: piece
    type(str_t), allocatable :: grown(:)
    integer :: i, n
    n = size(list)
    allocate (grown(n + 1))
    do i = 1, n
      call move_alloc(list(i)%s, grown(i)%s)
    end do
    grown(n + 1)%s = piece
    call move_alloc(grown, list)
  end subroutine push

  function env(name, default) result(v)
    character(len=*), intent(in) :: name
    character(len=*), intent(in), optional :: default
    character(len=:), allocatable :: v
    integer :: n, st
    call get_environment_variable(name, length=n, status=st)
    if (st /= 0 .or. n == 0) then
      if (present(default)) then
        v = default
      else
        v = ''
      end if
      return
    end if
    allocate (character(len=n) :: v)
    call get_environment_variable(name, value=v)
  end function env

  !> Path relative to the application root (APP_BASE_PATH, defaults to the cwd).
  function base_path(rel) result(p)
    character(len=*), intent(in) :: rel
    character(len=:), allocatable :: p
    p = env('APP_BASE_PATH', '.')//'/'//rel
  end function base_path

  function read_file(path, ok) result(content)
    character(len=*), intent(in) :: path
    logical, intent(out), optional :: ok
    character(len=:), allocatable :: content
    integer :: u, n, ios
    logical :: exists
    inquire (file=path, exist=exists, size=n)
    if (.not. exists) then
      content = ''
      if (present(ok)) ok = .false.
      return
    end if
    if (n <= 0) then
      content = ''
      if (present(ok)) ok = .true.
      return
    end if
    allocate (character(len=n) :: content)
    open (newunit=u, file=path, access='stream', form='unformatted', status='old', &
          action='read', iostat=ios)
    if (ios /= 0) then
      content = ''
      if (present(ok)) ok = .false.
      return
    end if
    read (u, iostat=ios) content
    close (u)
    if (present(ok)) ok = (ios == 0)
  end function read_file

  subroutine write_file(path, content)
    character(len=*), intent(in) :: path, content
    integer :: u
    open (newunit=u, file=path, access='stream', form='unformatted', status='replace', &
          action='write')
    write (u) content
    close (u)
  end subroutine write_file

end module fv_str
