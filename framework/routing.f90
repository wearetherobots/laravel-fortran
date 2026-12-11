! Laravel for FORTRAN — router.
! Routes are procedure pointers. Yes, FORTRAN has had those since 2003. Nobody told you.
module fv_routing
  use fv_str
  use fv_http
  implicit none
  private

  public :: action_i, route_t, routes, route_get, route_post, route_put, route_delete, route_find, route_match, route_list

  abstract interface
    subroutine action_i(req, res)
      import :: request_t, response_t
      type(request_t), intent(inout) :: req
      type(response_t), intent(inout) :: res
    end subroutine action_i
  end interface

  type :: route_t
    character(len=:), allocatable :: method, pattern, name, declares
    procedure(action_i), pointer, nopass :: action => null()
  end type route_t

  type(route_t), allocatable, save :: routes(:)

contains

  subroutine route_add(method, pattern, action, name, declares)
    character(len=*), intent(in) :: method, pattern
    procedure(action_i) :: action
    character(len=*), intent(in), optional :: name, declares
    type(route_t) :: r
    if (.not. allocated(routes)) allocate (routes(0))
    r%method = method
    r%pattern = pattern
    r%name = ''
    r%declares = ''
    if (present(name)) r%name = name
    if (present(declares)) r%declares = declares
    r%action => action
    routes = [routes, r]
  end subroutine route_add

  subroutine route_get(pattern, action, name, declares)
    character(len=*), intent(in) :: pattern
    procedure(action_i) :: action
    character(len=*), intent(in), optional :: name, declares
    call route_add('GET', pattern, action, name, declares)
  end subroutine route_get

  subroutine route_post(pattern, action, name, declares)
    character(len=*), intent(in) :: pattern
    procedure(action_i) :: action
    character(len=*), intent(in), optional :: name, declares
    call route_add('POST', pattern, action, name, declares)
  end subroutine route_post

  subroutine route_put(pattern, action, name, declares)
    character(len=*), intent(in) :: pattern
    procedure(action_i) :: action
    character(len=*), intent(in), optional :: name, declares
    call route_add('PUT', pattern, action, name, declares)
  end subroutine route_put

  subroutine route_delete(pattern, action, name, declares)
    character(len=*), intent(in) :: pattern
    procedure(action_i) :: action
    character(len=*), intent(in), optional :: name, declares
    call route_add('DELETE', pattern, action, name, declares)
  end subroutine route_delete

  !> Match "/papers/{id}" against "/papers/7", capturing id=7.
  logical function route_match(pattern, path, params)
    character(len=*), intent(in) :: pattern, path
    type(kv_t), allocatable, intent(inout) :: params(:)
    type(str_t), allocatable :: ps(:), xs(:)
    integer :: i, n
    character(len=:), allocatable :: seg

    route_match = .false.
    ps = split(pattern, '/')
    xs = split(path, '/')
    if (size(ps) /= size(xs)) return
    if (allocated(params)) deallocate (params)
    allocate (params(0))
    do i = 1, size(ps)
      seg = ps(i)%s
      n = len(seg)
      if (n >= 3 .and. seg(1:1) == '{' .and. seg(n:n) == '}') then
        call kv_set(params, seg(2:n - 1), url_decode(xs(i)%s))
      else if (seg /= xs(i)%s) then
        return
      end if
    end do
    route_match = .true.
  end function route_match

  !> Index of the matching route; 0 if no path matches, -1 if the path matches another verb.
  integer function route_find(method, path, params)
    character(len=*), intent(in) :: method, path
    type(kv_t), allocatable, intent(inout) :: params(:)
    integer :: i
    logical :: other_verb
    route_find = 0
    other_verb = .false.
    if (.not. allocated(routes)) return
    do i = 1, size(routes)
      if (route_match(routes(i)%pattern, path, params)) then
        if (routes(i)%method == method) then
          route_find = i
          return
        end if
        other_verb = .true.
      end if
    end do
    if (other_verb) route_find = -1
  end function route_find

  subroutine route_list()
    integer :: i
    character(len=*), parameter :: fmt = '(A7,1X,A24,1X,A18,1X,A)'
    write (*, fmt) pad('METHOD', 7), pad('URI', 24), pad('NAME', 18), 'IMPLICIT NONE (declared inputs)'
    write (*, '(A)') repeat('-', 79)
    if (.not. allocated(routes)) return
    do i = 1, size(routes)
      write (*, fmt) pad(routes(i)%method, 7), pad(routes(i)%pattern, 24), pad(routes(i)%name, 18), &
        routes(i)%declares
    end do
  end subroutine route_list

end module fv_routing
