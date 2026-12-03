module app_home_controller
  use, intrinsic :: iso_fortran_env, only: compiler_version
  use fv_str
  use fv_http
  use fv_view
  use fv_orm, only: model_t
  use app_models_paper
  implicit none
  private
  public :: home_index

contains

  subroutine home_index(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(kv_t), allocatable :: ctx(:)
    type(model_t) :: papers
    papers = paper()
    call kv_set(ctx, 'compiler', compiler_version())
    call kv_set(ctx, 'papers', str(papers%count()))
    call kv_set(ctx, 'pi', str(4d0*atan(1d0), 'F20.15'))
    call kv_set(ctx, 'year', '1957')
    call kv_set(ctx, '_token', req%csrf)
    call res%html(view('welcome', ctx, 'layouts.app'))
  end subroutine home_index

end module app_home_controller
