! A Paper. The schema is the column widths. Choose wisely.
module app_models_paper
  use fv_orm
  implicit none
  private
  public :: paper

contains

  function paper() result(m)
    type(model_t) :: m
    m = model('papers', [column('title', 96), column('author', 48), column('year', 4)])
  end function paper

end module app_models_paper
