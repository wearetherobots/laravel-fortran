! Laravel for FORTRAN — Punch templates.
! Blade's cousin who never left the computer lab.
!
!   {{ name }}           escaped output
!   {!! html !!}         raw output
!   {{ pi | F8.3 }}      any FORTRAN edit descriptor: F, E, ES, EN, G, I, B, O, Z
!   @csrf                hidden CSRF field
!   @include('partial')  include another template with the same context
!   @foreach(rows as row) ... {{ row.title }} ... @endforeach
!                        loop over a kv_list_t passed to view(..., lists=)
module fv_view
  use fv_str
  use fv_http, only: kv_t, kv_get, kv_set
  implicit none
  private

  public :: view, render_string, apply_format, kv_list_t, kv_list_push

  !> One row of a list: its own key/value context.
  type :: ctx_t
    type(kv_t), allocatable :: kv(:)
  end type ctx_t

  !> A named list of rows for @foreach(key as var).
  type :: kv_list_t
    character(len=:), allocatable :: key
    type(ctx_t), allocatable :: items(:)
  end type kv_list_t

contains

  function view_path(name) result(p)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: p
    p = base_path('resources/views/'//replace_all(name, '.', '/')//'.punch.html')
  end function view_path

  !> Render a view; optionally wrap it in a layout that prints {!! content !!}.
  function view(name, ctx, layout, lists) result(html)
    character(len=*), intent(in) :: name
    type(kv_t), allocatable, intent(in) :: ctx(:)
    character(len=*), intent(in), optional :: layout
    type(kv_list_t), intent(in), optional :: lists(:)
    character(len=:), allocatable :: html
    type(kv_t), allocatable :: outer(:)
    logical :: ok

    html = render_string(read_file(view_path(name), ok), ctx, lists)
    if (.not. ok) html = '<pre>View ['//html_escape(name)//'] not found. Check your card deck.</pre>'
    if (present(layout)) then
      if (len(layout) > 0) then
        if (allocated(ctx)) then
          outer = ctx
        else
          allocate (outer(0))
        end if
        call kv_set(outer, 'content', html)
        html = render_string(read_file(view_path(layout)), outer)
      end if
    end if
  end function view

  !> Append one row (its context) to the list named key, creating the list if needed.
  subroutine kv_list_push(lists, key, item)
    type(kv_list_t), allocatable, intent(inout) :: lists(:)
    character(len=*), intent(in) :: key
    type(kv_t), allocatable, intent(in) :: item(:)
    type(kv_list_t), allocatable :: grown(:)
    type(ctx_t), allocatable :: rows(:)
    integer :: k, n
    if (.not. allocated(lists)) allocate (lists(0))
    k = list_find(lists, key)
    if (k == 0) then
      n = size(lists)
      allocate (grown(n + 1))
      grown(1:n) = lists
      grown(n + 1)%key = key
      allocate (grown(n + 1)%items(0))
      call move_alloc(grown, lists)
      k = n + 1
    end if
    n = size(lists(k)%items)
    allocate (rows(n + 1))
    rows(1:n) = lists(k)%items
    if (allocated(item)) rows(n + 1)%kv = item
    call move_alloc(rows, lists(k)%items)
  end subroutine kv_list_push

  pure integer function list_find(lists, key)
    type(kv_list_t), intent(in) :: lists(:)
    character(len=*), intent(in) :: key
    integer :: k
    list_find = 0
    do k = 1, size(lists)
      if (lists(k)%key == key) then
        list_find = k
        return
      end if
    end do
  end function list_find

  recursive function render_string(src, ctx, lists) result(out)
    character(len=*), intent(in) :: src
    type(kv_t), allocatable, intent(in) :: ctx(:)
    type(kv_list_t), intent(in), optional :: lists(:)
    character(len=:), allocatable :: out
    character(len=:), allocatable :: expr, key, fmt, partial, var, body
    type(kv_t), allocatable :: scope(:)
    integer :: i, j, bar, b, e, k, r, f

    out = ''
    i = 1
    do while (i <= len(src))
      if (at(src, i, '{!!')) then
        j = index(src(i + 3:), '!!}')
        if (j == 0) then
          out = out//src(i:)
          exit
        end if
        expr = trim(adjustl(src(i + 3:i + 1 + j)))
        out = out//kv_get(ctx, expr)
        i = i + 3 + j + 2
      else if (at(src, i, '{{')) then
        j = index(src(i + 2:), '}}')
        if (j == 0) then
          out = out//src(i:)
          exit
        end if
        expr = trim(adjustl(src(i + 2:i + j)))
        bar = index(expr, '|')
        if (bar > 0) then
          key = trim(expr(1:bar - 1))
          fmt = trim(adjustl(expr(bar + 1:)))
          out = out//html_escape(apply_format(kv_get(ctx, key), fmt))
        else
          out = out//html_escape(kv_get(ctx, expr))
        end if
        i = i + 2 + j + 1
      else if (at(src, i, '@foreach(')) then
        ! ponytail: no nested @foreach (first @endforeach closes); nest via @include if ever needed.
        j = index(src(i + 9:), ')')
        b = i + 9 + j
        e = 0
        if (j > 0) e = index(src(b:), '@endforeach')
        expr = src(i + 9:max(i + 8, i + 7 + j))
        bar = index(expr, ' as ')
        if (j == 0 .or. e == 0 .or. bar == 0) then
          out = out//src(i:)
          exit
        end if
        key = trim(adjustl(expr(1:bar - 1)))
        var = trim(adjustl(expr(bar + 4:)))
        body = src(b:b + e - 2)
        k = 0
        if (present(lists)) k = list_find(lists, key)
        if (k > 0) then
          do r = 1, size(lists(k)%items)
            if (allocated(ctx)) then
              scope = ctx
            else
              allocate (scope(0))
            end if
            if (allocated(lists(k)%items(r)%kv)) then
              do f = 1, size(lists(k)%items(r)%kv)
                call kv_set(scope, var//'.'//lists(k)%items(r)%kv(f)%key, lists(k)%items(r)%kv(f)%val)
              end do
            end if
            out = out//render_string(body, scope, lists)
            deallocate (scope)
          end do
        end if
        i = b + e - 1 + len('@endforeach')
      else if (at(src, i, '@csrf')) then
        out = out//'<input type="hidden" name="_token" value="'//html_escape(kv_get(ctx, '_token'))//'">'
        i = i + 5
      else if (at(src, i, "@include('")) then
        j = index(src(i + 10:), "')")
        if (j == 0) then
          out = out//src(i:)
          exit
        end if
        partial = src(i + 10:i + 8 + j)
        out = out//render_string(read_file(base_path('resources/views/'// &
                                                     replace_all(partial, '.', '/')//'.punch.html')), ctx, lists)
        i = i + 10 + j + 1
      else
        out = out//src(i:i)
        i = i + 1
      end if
    end do
  end function render_string

  pure logical function at(s, i, token)
    character(len=*), intent(in) :: s, token
    integer, intent(in) :: i
    at = .false.
    if (i + len(token) - 1 > len(s)) return
    at = s(i:i + len(token) - 1) == token
  end function at

  !> Apply a FORTRAN edit descriptor to a value. Integers for I/B/O/Z, real(8) for the rest.
  function apply_format(v, fmt) result(r)
    character(len=*), intent(in) :: v, fmt
    character(len=:), allocatable :: r
    character(len=128) :: buf
    real(8) :: x
    integer :: n, ios
    character(len=1) :: kind

    r = v
    if (len_trim(fmt) == 0) return
    kind = upper(fmt(1:1))
    if (kind == 'I' .or. kind == 'B' .or. kind == 'O' .or. kind == 'Z') then
      read (v, *, iostat=ios) n
      if (ios /= 0) return
      write (buf, '('//trim(fmt)//')', iostat=ios) n
    else
      read (v, *, iostat=ios) x
      if (ios /= 0) return
      write (buf, '('//trim(fmt)//')', iostat=ios) x
    end if
    if (ios /= 0) return
    r = trim(adjustl(buf))
  end function apply_format

end module fv_view
