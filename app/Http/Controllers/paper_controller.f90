module app_paper_controller
  use fv_str
  use fv_http
  use fv_view
  use fv_orm
  use app_models_paper
  implicit none
  private
  public :: paper_index, paper_show, paper_store, paper_update, paper_destroy, paper_api_index

contains

  subroutine paper_index(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    type(kv_t), allocatable :: ctx(:), rowctx(:)
    type(row_t), allocatable :: rows(:)
    character(len=:), allocatable :: html
    integer :: i

    papers = paper()
    rows = papers%all()
    html = ''
    do i = 1, size(rows)
      if (allocated(rowctx)) deallocate (rowctx)
      call kv_set(rowctx, 'id', rows(i)%get('id'))
      call kv_set(rowctx, 'title', rows(i)%get('title'))
      call kv_set(rowctx, 'author', rows(i)%get('author'))
      call kv_set(rowctx, 'year', rows(i)%get('year'))
      html = html//view('papers.row', rowctx)
    end do
    call kv_set(ctx, 'rows', html)
    call kv_set(ctx, 'count', str(size(rows)))
    call kv_set(ctx, '_token', req%csrf)
    call res%html(view('papers.index', ctx, 'layouts.app'))
  end subroutine paper_index

  subroutine paper_show(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    type(kv_t), allocatable :: ctx(:)
    type(row_t) :: row
    character(len=:), allocatable :: raw
    integer :: id, ios

    raw = req%param('id')
    read (raw, *, iostat=ios) id
    if (ios /= 0) id = 0
    papers = paper()
    if (.not. papers%find(id, row)) then
      call kv_set(ctx, 'status', '404')
      call kv_set(ctx, 'title', 'Record Not Found')
      call kv_set(ctx, 'detail', 'READ error: end of file on unit papers, record '//raw//'.')
      call res%html(view('errors.generic', ctx, 'layouts.app'), 404)
      return
    end if
    call kv_set(ctx, 'id', str(row%id))
    call kv_set(ctx, 'title', row%get('title'))
    call kv_set(ctx, 'author', row%get('author'))
    call kv_set(ctx, 'year', row%get('year'))
    call kv_set(ctx, 'age', str(2026 - to_int(row%get('year'))))
    call res%html(view('papers.show', ctx, 'layouts.app'))
  end subroutine paper_show

  subroutine paper_store(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    type(kv_t), allocatable :: attrs(:), ctx(:)
    integer :: id, year, ios
    character(len=:), allocatable :: title, ystr

    title = trim(adjustl(req%get('title')))
    ystr = trim(adjustl(req%get('year')))
    read (ystr, *, iostat=ios) year
    if (len(title) == 0 .or. ios /= 0 .or. year < 1 .or. year > 9999) then
      call kv_set(ctx, 'status', '422')
      call kv_set(ctx, 'title', 'Validation Failed')
      call kv_set(ctx, 'detail', 'A title is required and the year must fit in I4.')
      call res%html(view('errors.generic', ctx, 'layouts.app'), 422)
      return
    end if
    call kv_set(attrs, 'title', title)
    call kv_set(attrs, 'author', trim(adjustl(req%get('author', 'Anonymous'))))
    call kv_set(attrs, 'year', str(year))
    papers = paper()
    id = papers%create(attrs)
    call res%redirect('/papers/'//str(id))
  end subroutine paper_store

  !> PUT /papers/{id}: change only the fields that were sent.
  subroutine paper_update(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    type(kv_t), allocatable :: attrs(:), ctx(:)
    integer :: id, year, ios
    logical :: bad
    character(len=:), allocatable :: v

    id = to_int(req%param('id'))
    allocate (attrs(0))
    bad = .false.
    if (kv_has(req%input, 'title')) then
      v = trim(adjustl(req%get('title')))
      bad = len(v) == 0
      call kv_set(attrs, 'title', v)
    end if
    if (kv_has(req%input, 'author')) call kv_set(attrs, 'author', trim(adjustl(req%get('author'))))
    if (kv_has(req%input, 'year')) then
      v = req%get('year')
      read (v, *, iostat=ios) year
      bad = bad .or. ios /= 0 .or. year < 1 .or. year > 9999
      call kv_set(attrs, 'year', str(year))
    end if
    if (bad) then
      call kv_set(ctx, 'status', '422')
      call kv_set(ctx, 'title', 'Validation Failed')
      call kv_set(ctx, 'detail', 'A title cannot be blank and the year must fit in I4.')
      call res%html(view('errors.generic', ctx, 'layouts.app'), 422)
      return
    end if
    papers = paper()
    if (.not. papers%update(id, attrs)) then
      call not_found(res, req%param('id'))
      return
    end if
    call res%redirect('/papers/'//str(id))
  end subroutine paper_update

  !> DELETE /papers/{id}: soft delete, then back to the deck.
  subroutine paper_destroy(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    papers = paper()
    if (.not. papers%delete(to_int(req%param('id')))) then
      call not_found(res, req%param('id'))
      return
    end if
    call res%redirect('/papers')
  end subroutine paper_destroy

  subroutine not_found(res, raw)
    type(response_t), intent(inout) :: res
    character(len=*), intent(in) :: raw
    type(kv_t), allocatable :: ctx(:)
    call kv_set(ctx, 'status', '404')
    call kv_set(ctx, 'title', 'Record Not Found')
    call kv_set(ctx, 'detail', 'READ error: end of file on unit papers, record '//raw//'.')
    call res%html(view('errors.generic', ctx, 'layouts.app'), 404)
  end subroutine not_found

  subroutine paper_api_index(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    type(model_t) :: papers
    type(row_t), allocatable :: rows(:)
    character(len=:), allocatable :: json
    integer :: i

    papers = paper()
    rows = papers%all()
    json = '{"data":['
    do i = 1, size(rows)
      if (i > 1) json = json//','
      json = json//'{"id":'//str(rows(i)%id)// &
             ',"title":"'//json_escape(rows(i)%get('title'))//'"'// &
             ',"author":"'//json_escape(rows(i)%get('author'))//'"'// &
             ',"year":'//rows(i)%get('year')//'}'
    end do
    json = json//'],"meta":{"count":'//str(size(rows))//',"indexed_from":1,"path":"'// &
           json_escape(req%path)//'"}}'
    call res%json(json)
  end subroutine paper_api_index

  integer function to_int(s)
    character(len=*), intent(in) :: s
    integer :: ios
    read (s, *, iostat=ios) to_int
    if (ios /= 0) to_int = 0
  end function to_int

end module app_paper_controller
