! Laravel for FORTRAN — HTTP kernel.
! Capture the request, find the route, run the middleware, call the controller, emit.
module fv_kernel
  use fv_str
  use fv_http
  use fv_view
  use fv_routing
  use fv_middleware
  implicit none
  private

  public :: kernel_handle, kernel_dispatch

contains

  !> Pure dispatch, separated from CGI I/O so tests can drive it directly.
  function kernel_dispatch(req) result(res)
    type(request_t), intent(inout) :: req
    type(response_t) :: res
    integer :: idx, i
    logical :: halt
    type(kv_t), allocatable :: ctx(:)

    halt = .false.
    ! Method spoofing: HTML forms can only POST, so `_method=PUT|DELETE` picks the real verb.
    if (req%method == 'POST') then
      select case (upper(req%get('_method')))
      case ('PUT', 'DELETE')
        req%method = upper(req%get('_method'))
      end select
    end if
    idx = route_find(req%method, req%path, req%params)

    if (idx == 0) then
      call kv_set(ctx, 'status', '404')
      call kv_set(ctx, 'title', 'Not Found')
      call kv_set(ctx, 'detail', 'FORMAT error: no route matches '//req%path)
      call res%html(view('errors.generic', ctx, 'layouts.app'), 404)
      halt = .true.
    else if (idx == -1) then
      call kv_set(ctx, 'status', '405')
      call kv_set(ctx, 'title', 'Method Not Allowed')
      call kv_set(ctx, 'detail', req%method//' is not a valid statement for '//req%path)
      call res%html(view('errors.generic', ctx, 'layouts.app'), 405)
      halt = .true.
    else
      req%declared = routes(idx)%declares
    end if

    if (allocated(stack) .and. .not. halt) then
      do i = 1, size(stack)
        if (associated(stack(i)%before)) call stack(i)%before(req, res, halt)
        if (halt) exit
      end do
    end if

    if (.not. halt) call routes(idx)%action(req, res)

    if (allocated(stack)) then
      do i = 1, size(stack)
        if (associated(stack(i)%after)) call stack(i)%after(req, res)
      end do
    end if
  end function kernel_dispatch

  subroutine kernel_handle()
    type(request_t) :: req
    type(response_t) :: res
    req = request_capture()
    res = kernel_dispatch(req)
    call res%emit()
  end subroutine kernel_handle

end module fv_kernel
