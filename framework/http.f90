! Laravel for FORTRAN — HTTP request and response over CGI.
! One request, one process. The way Backus would have wanted, had he heard of HTTP.
module fv_http
  use, intrinsic :: iso_fortran_env, only: input_unit, output_unit, iostat_eor, iostat_end
  use fv_str
  implicit none
  private

  public :: kv_t, request_t, response_t, kv_set, kv_push, kv_get, kv_has, request_capture, status_text
  public :: parse_pairs

  type :: kv_t
    character(len=:), allocatable :: key, val
  end type kv_t

  type :: request_t
    character(len=:), allocatable :: method, path, query, body, csrf, declared
    logical :: csrf_is_new = .false.
    type(kv_t), allocatable :: params(:), input(:), cookies(:)
  contains
    procedure :: get => req_input
    procedure :: param => req_param
    procedure :: cookie => req_cookie
  end type request_t

  type :: response_t
    integer :: status = 200
    type(kv_t), allocatable :: headers(:)
    character(len=:), allocatable :: body
  contains
    procedure :: header => res_header
    procedure :: html => res_html
    procedure :: json => res_json
    procedure :: redirect => res_redirect
    procedure :: emit => res_emit
  end type response_t

contains

  ! ---------------------------------------------------------------- key/value lists

  !> Append without de-duplicating (headers such as Set-Cookie may repeat).
  subroutine kv_push(list, key, val)
    type(kv_t), allocatable, intent(inout) :: list(:)
    character(len=*), intent(in) :: key, val
    type(kv_t), allocatable :: grown(:)
    integer :: i, n
    if (.not. allocated(list)) allocate (list(0))
    n = size(list)
    allocate (grown(n + 1))
    do i = 1, n
      call move_alloc(list(i)%key, grown(i)%key)
      call move_alloc(list(i)%val, grown(i)%val)
    end do
    grown(n + 1)%key = key
    grown(n + 1)%val = val
    call move_alloc(grown, list)
  end subroutine kv_push

  subroutine kv_set(list, key, val)
    type(kv_t), allocatable, intent(inout) :: list(:)
    character(len=*), intent(in) :: key, val
    integer :: i, n
    type(kv_t), allocatable :: grown(:)
    if (.not. allocated(list)) allocate (list(0))
    do i = 1, size(list)
      if (list(i)%key == key) then
        list(i)%val = val
        return
      end if
    end do
    n = size(list)
    allocate (grown(n + 1))
    do i = 1, n
      call move_alloc(list(i)%key, grown(i)%key)
      call move_alloc(list(i)%val, grown(i)%val)
    end do
    grown(n + 1)%key = key
    grown(n + 1)%val = val
    call move_alloc(grown, list)
  end subroutine kv_set

  function kv_get(list, key, default) result(v)
    type(kv_t), allocatable, intent(in) :: list(:)
    character(len=*), intent(in) :: key
    character(len=*), intent(in), optional :: default
    character(len=:), allocatable :: v
    integer :: i
    if (allocated(list)) then
      do i = 1, size(list)
        if (list(i)%key == key) then
          v = list(i)%val
          return
        end if
      end do
    end if
    if (present(default)) then
      v = default
    else
      v = ''
    end if
  end function kv_get

  logical function kv_has(list, key)
    type(kv_t), allocatable, intent(in) :: list(:)
    character(len=*), intent(in) :: key
    integer :: i
    kv_has = .false.
    if (.not. allocated(list)) return
    do i = 1, size(list)
      if (list(i)%key == key) then
        kv_has = .true.
        return
      end if
    end do
  end function kv_has

  !> Parse "a=1&b=2" (or "a=1; b=2" for cookies) into a list.
  subroutine parse_pairs(s, delim, list)
    character(len=*), intent(in) :: s
    character(len=1), intent(in) :: delim
    type(kv_t), allocatable, intent(inout) :: list(:)
    type(str_t), allocatable :: parts(:)
    integer :: i, eq
    character(len=:), allocatable :: piece
    if (.not. allocated(list)) allocate (list(0))
    parts = split(s, delim)
    do i = 1, size(parts)
      piece = trim(adjustl(parts(i)%s))
      if (len(piece) == 0) cycle
      eq = index(piece, '=')
      if (eq == 0) then
        call kv_set(list, url_decode(piece), '')
      else
        call kv_set(list, url_decode(piece(1:eq - 1)), url_decode(piece(eq + 1:)))
      end if
    end do
  end subroutine parse_pairs

  ! ---------------------------------------------------------------- request

  function request_capture() result(req)
    type(request_t) :: req
    character(len=:), allocatable :: uri, ctype
    integer :: q, n, ios

    req%method = upper(env('REQUEST_METHOD', 'GET'))
    uri = env('REQUEST_URI', '/')
    q = index(uri, '?')
    if (q > 0) then
      req%path = uri(1:q - 1)
      req%query = uri(q + 1:)
    else
      req%path = uri
      req%query = env('QUERY_STRING', '')
    end if
    if (len(req%path) == 0) req%path = '/'
    if (len(req%path) > 1 .and. ends_with(req%path, '/')) req%path = req%path(1:len(req%path) - 1)

    allocate (req%params(0), req%input(0), req%cookies(0))
    req%declared = ''
    call parse_pairs(req%query, '&', req%input)
    call parse_pairs(env('HTTP_COOKIE', ''), ';', req%cookies)

    req%body = ''
    if (req%method == 'POST' .or. req%method == 'PUT' .or. req%method == 'PATCH') then
      ctype = env('CONTENT_LENGTH', '0')
      read (ctype, *, iostat=ios) n
      if (ios /= 0) n = 0
      if (n > 0) req%body = read_stdin(n)
      ctype = lower(env('CONTENT_TYPE', ''))
      if (starts_with(ctype, 'application/x-www-form-urlencoded')) then
        call parse_pairs(req%body, '&', req%input)
      end if
    end if

    req%csrf = kv_get(req%cookies, 'XSRF-TOKEN')
    if (len(req%csrf) < 32) then
      req%csrf = new_token()
      req%csrf_is_new = .true.
    end if
  end function request_capture

  function read_stdin(n) result(body)
    integer, intent(in) :: n
    character(len=:), allocatable :: body
    character(len=1) :: c
    integer :: got, ios
    body = ''
    got = 0
    do while (got < n)
      read (input_unit, '(A1)', advance='no', iostat=ios) c
      if (ios == iostat_eor) then
        body = body//achar(10)
      else if (ios /= 0) then
        exit
      else
        body = body//c
      end if
      got = got + 1
    end do
  end function read_stdin

  function new_token() result(t)
    character(len=:), allocatable :: t
    character(len=*), parameter :: hex = '0123456789abcdef'
    real :: r
    integer :: i
    call random_seed()
    t = ''
    do i = 1, 40
      call random_number(r)
      t = t//hex(int(r*16) + 1:int(r*16) + 1)
    end do
  end function new_token

  function req_input(self, key, default) result(v)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: key
    character(len=*), intent(in), optional :: default
    character(len=:), allocatable :: v
    if (present(default)) then
      v = kv_get(self%input, key, default)
    else
      v = kv_get(self%input, key)
    end if
  end function req_input

  function req_param(self, key) result(v)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: key
    character(len=:), allocatable :: v
    v = kv_get(self%params, key)
  end function req_param

  function req_cookie(self, key) result(v)
    class(request_t), intent(in) :: self
    character(len=*), intent(in) :: key
    character(len=:), allocatable :: v
    v = kv_get(self%cookies, key)
  end function req_cookie

  ! ---------------------------------------------------------------- response

  subroutine res_header(self, key, val)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: key, val
    call kv_push(self%headers, key, val)
  end subroutine res_header

  subroutine res_html(self, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(in), optional :: status
    if (present(status)) self%status = status
    call self%header('Content-Type', 'text/html; charset=utf-8')
    self%body = body
  end subroutine res_html

  subroutine res_json(self, body, status)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: body
    integer, intent(in), optional :: status
    if (present(status)) self%status = status
    call self%header('Content-Type', 'application/json')
    self%body = body
  end subroutine res_json

  subroutine res_redirect(self, location)
    class(response_t), intent(inout) :: self
    character(len=*), intent(in) :: location
    self%status = 303
    call self%header('Location', location)
    self%body = ''
  end subroutine res_redirect

  subroutine res_emit(self)
    class(response_t), intent(inout) :: self
    integer :: i
    character(len=*), parameter :: crlf = achar(13)//achar(10)
    if (.not. allocated(self%headers)) allocate (self%headers(0))
    if (.not. allocated(self%body)) self%body = ''
    write (output_unit, '(A)', advance='no') 'Status: '//str(self%status)//' '// &
      status_text(self%status)//crlf
    do i = 1, size(self%headers)
      write (output_unit, '(A)', advance='no') self%headers(i)%key//': '//self%headers(i)%val//crlf
    end do
    write (output_unit, '(A)', advance='no') crlf
    if (len(self%body) > 0) write (output_unit, '(A)', advance='no') self%body
    flush (output_unit)
  end subroutine res_emit

  function status_text(code) result(t)
    integer, intent(in) :: code
    character(len=:), allocatable :: t
    select case (code)
    case (200); t = 'OK'
    case (201); t = 'Created'
    case (303); t = 'See Other'
    case (404); t = 'Not Found'
    case (405); t = 'Method Not Allowed'
    case (419); t = 'Page Expired'
    case (422); t = 'Unprocessable Content'
    case (500); t = 'Internal Server Error'
    case default; t = 'Unknown'
    end select
  end function status_text

end module fv_http
