! Routes. The `declares` list is the route's IMPLICIT NONE block:
! any input not declared here is rejected with 422 before your controller ever sees it.
module routes_web
  use fv_routing
  use fv_middleware
  use app_home_controller
  use app_paper_controller
  use app_benchmark_controller
  implicit none
  private
  public :: boot

contains

  subroutine boot()
    call route_get('/', home_index, 'home')
    call route_get('/papers', paper_index, 'papers.index')
    call route_post('/papers', paper_store, 'papers.store', declares='title,author,year')
    call route_get('/papers/{id}', paper_show, 'papers.show')
    call route_put('/papers/{id}', paper_update, 'papers.update', declares='title,author,year')
    call route_delete('/papers/{id}', paper_destroy, 'papers.destroy')
    call route_get('/api/papers', paper_api_index, 'api.papers.index')
    call route_get('/benchmark', benchmark_run, 'benchmark', declares='n')

    call middleware_use('IMPLICIT-NONE', before=implicit_none)
    call middleware_use('VERIFY-CSRF-TOKEN', before=verify_csrf_token)
    call middleware_use('PUNCH-CARD-HEADERS', after=punch_card_headers)
    call middleware_use('XSRF-COOKIE', after=xsrf_cookie)
  end subroutine boot

end module routes_web
