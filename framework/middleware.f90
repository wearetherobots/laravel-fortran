! Laravel for FORTRAN — middleware.
!
!   IMPLICIT-NONE       Every request input must be declared on the route, or the request is
!                       rejected with 422. Tracking parameters die here. You're welcome.
!   VERIFY-CSRF-TOKEN   POST/PUT/PATCH/DELETE must carry the token from the XSRF-TOKEN cookie, else 419.
!   PUNCH-CARD-HEADERS  Adds X-Powered-By and friends.
!   XSRF-COOKIE         Hands out the CSRF cookie.
module fv_middleware
  use fv_str
  use fv_http
  use fv_view, only: view
  implicit none
  private

  public :: before_i, after_i, middleware_t, stack, middleware_use
  public :: implicit_none, verify_csrf_token, punch_card_headers, xsrf_cookie

  abstract interface
    subroutine before_i(req, res, halt)
      import :: request_t, response_t
      type(request_t), intent(inout) :: req
      type(response_t), intent(inout) :: res
      logical, intent(inout) :: halt
    end subroutine before_i
    subroutine after_i(req, res)
      import :: request_t, response_t
      type(request_t), intent(inout) :: req
      type(response_t), intent(inout) :: res
    end subroutine after_i
  end interface

  type :: middleware_t
    character(len=:), allocatable :: name
    procedure(before_i), pointer, nopass :: before => null()
    procedure(after_i), pointer, nopass :: after => null()
  end type middleware_t

  type(middleware_t), allocatable, save :: stack(:)

contains

  subroutine middleware_use(name, before, after)
    character(len=*), intent(in) :: name
    procedure(before_i), optional :: before
    procedure(after_i), optional :: after
    type(middleware_t) :: m
    if (.not. allocated(stack)) allocate (stack(0))
    m%name = name
    if (present(before)) m%before => before
    if (present(after)) m%after => after
    stack = [stack, m]
  end subroutine middleware_use

  subroutine error_page(res, status, title, detail)
    type(response_t), intent(inout) :: res
    integer, intent(in) :: status
    character(len=*), intent(in) :: title, detail
    type(kv_t), allocatable :: ctx(:)
    call kv_set(ctx, 'status', str(status))
    call kv_set(ctx, 'title', title)
    call kv_set(ctx, 'detail', detail)
    call res%html(view('errors.generic', ctx, 'layouts.app'), status)
  end subroutine error_page

  subroutine implicit_none(req, res, halt)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    logical, intent(inout) :: halt
    integer :: i
    character(len=:), allocatable :: key
    do i = 1, size(req%input)
      key = req%input(i)%key
      if (key == '_token' .or. key == '_method') cycle
      if (index(','//req%declared//',', ','//key//',') == 0) then
        call error_page(res, 422, 'IMPLICIT NONE', &
                        'Symbol '''//key//''' at (1) has no IMPLICIT type. '// &
                        'Declare it on the route or stop sending it.')
        halt = .true.
        return
      end if
    end do
  end subroutine implicit_none

  subroutine verify_csrf_token(req, res, halt)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    logical, intent(inout) :: halt
    if (req%method == 'GET' .or. req%method == 'HEAD' .or. req%method == 'OPTIONS') return
    if (req%csrf_is_new .or. req%get('_token') /= req%csrf) then
      call error_page(res, 419, 'Page Expired', &
                      'CSRF token mismatch. Like your punch cards, it got shuffled.')
      halt = .true.
    end if
  end subroutine verify_csrf_token

  subroutine punch_card_headers(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    call res%header('X-Powered-By', 'FORTRAN (Laravel for FORTRAN)')
    call res%header('X-Punch-Card-Columns', '80')
    call res%header('X-Precision', 'double')
    call res%header('X-Content-Type-Options', 'nosniff')
    if (req%method == 'HEAD') res%body = ''
  end subroutine punch_card_headers

  subroutine xsrf_cookie(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    if (req%csrf_is_new) then
      call res%header('Set-Cookie', 'XSRF-TOKEN='//req%csrf//'; Path=/; SameSite=Lax; HttpOnly')
    end if
  end subroutine xsrf_cookie

end module fv_middleware
