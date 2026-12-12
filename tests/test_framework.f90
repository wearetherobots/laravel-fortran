! Unit tests. No framework, just assertions and an exit code, like our forefathers.
program test_framework
  use fv_str
  use fv_http
  use fv_view
  use fv_routing
  use fv_orm
  use fv_kernel
  use routes_web, only: boot
  implicit none
  integer :: passed = 0, failed = 0

  call boot()
  call test_strings()
  call test_router()
  call test_templates()
  call test_foreach()
  call test_orm()
  call test_kernel()
  call test_orm_update()
  call test_orm_delete()
  call test_method_spoofing()
  call test_make_model()

  write (*, '(A)') ''
  write (*, '(A)') '  Tests: '//str(passed)//' passed, '//str(failed)//' failed'
  if (failed > 0) error stop 1

contains

  subroutine check(name, ok)
    character(len=*), intent(in) :: name
    logical, intent(in) :: ok
    if (ok) then
      passed = passed + 1
      write (*, '(A)') '  PASS  '//name
    else
      failed = failed + 1
      write (*, '(A)') '  FAIL  '//name
    end if
  end subroutine check

  subroutine test_strings()
    type(str_t), allocatable :: parts(:)
    call check('url_decode handles + and %XX', url_decode('a+b%2Fc%3D1') == 'a b/c=1')
    call check('html_escape escapes the usual suspects', &
               html_escape('<a href="x">&</a>') == '&lt;a href=&quot;x&quot;&gt;&amp;&lt;/a&gt;')
    call check('json_escape escapes quotes', json_escape('say "hi"') == 'say \"hi\"')
    call check('replace_all', replace_all('a.b.c', '.', '/') == 'a/b/c')
    parts = split('/papers//7/', '/')
    call check('split skips empty segments', size(parts) == 2 .and. parts(2)%s == '7')
    call check('pad truncates to the column width', pad('FORTRAN77', 7) == 'FORTRAN')
  end subroutine test_strings

  subroutine test_router()
    type(kv_t), allocatable :: params(:)
    call check('static route matches', route_match('/papers', '/papers', params))
    call check('param route matches', route_match('/papers/{id}', '/papers/42', params))
    call check('param route captures {id}', kv_get(params, 'id') == '42')
    call check('segment count must agree', .not. route_match('/papers/{id}', '/papers/1/2', params))
    call check('route_find resolves GET /', route_find('GET', '/', params) > 0)
    call check('route_find reports 405 for the wrong verb', route_find('DELETE', '/papers', params) == -1)
    call check('route_find reports 404 for nonsense', route_find('GET', '/cobol', params) == 0)
  end subroutine test_router

  subroutine test_templates()
    type(kv_t), allocatable :: ctx(:)
    call kv_set(ctx, 'name', '<Backus>')
    call kv_set(ctx, 'pi', '3.14159265')
    call kv_set(ctx, 'n', '1957')
    call kv_set(ctx, '_token', 'abc')
    call check('{{ }} escapes', render_string('Hi {{ name }}', ctx) == 'Hi &lt;Backus&gt;')
    call check('{!! !!} is raw', render_string('{!! name !!}', ctx) == '<Backus>')
    call check('F edit descriptor', render_string('{{ pi | F5.2 }}', ctx) == '3.14')
    call check('ES edit descriptor', render_string('{{ pi | ES10.3 }}', ctx) == '3.142E+00')
    call check('Z edit descriptor', render_string('{{ n | Z0 }}', ctx) == '7A5')
    call check('bad descriptor falls back to the value', apply_format('abc', 'F8.3') == 'abc')
    call check('@csrf renders a hidden field', &
               index(render_string('@csrf', ctx), 'name="_token" value="abc"') > 0)
  end subroutine test_templates

  subroutine test_foreach()
    type(kv_t), allocatable :: ctx(:), item(:)
    type(kv_list_t), allocatable :: lists(:)
    character(len=*), parameter :: tpl = '[@foreach(rows as row)<{{ row.id | I3.3 }}:{{ row.title }}>@endforeach]'
    allocate (ctx(0), lists(0))
    call check('@foreach with zero items renders nothing', render_string(tpl, ctx, lists) == '[]')
    call check('@foreach without lists renders nothing', render_string(tpl, ctx) == '[]')
    call kv_set(item, 'id', '1')
    call kv_set(item, 'title', 'FORTRAN')
    call kv_list_push(lists, 'rows', item)
    deallocate (item)
    call kv_set(item, 'id', '2')
    call kv_set(item, 'title', '<FFT>')
    call kv_list_push(lists, 'rows', item)
    call check('@foreach renders two items in order', &
               render_string(tpl, ctx, lists) == '[<001:FORTRAN><002:&lt;FFT&gt;>]')
    call check('@foreach escapes inside the loop', index(render_string(tpl, ctx, lists), '<FFT>') == 0)
    call kv_set(ctx, 'who', 'outer')
    call check('@foreach sees the outer context', &
               render_string('@foreach(rows as r){{ who }}@endforeach', ctx, lists) == 'outerouter')
  end subroutine test_foreach

  subroutine test_orm()
    type(model_t) :: m
    type(kv_t), allocatable :: a(:)
    type(row_t) :: r
    integer :: id
    call execute_command_line('mkdir -p database')
    m = model('test_widgets', [column('name', 10), column('size', 3)])
    call m%migrate()
    call check('fresh table is empty', m%count() == 0)
    call kv_set(a, 'name', 'a very long widget name')
    call kv_set(a, 'size', '42')
    id = m%create(a)
    call check('first id is 1, as Backus intended', id == 1)
    call kv_set(a, 'name', 'second')
    id = m%create(a)
    call check('count follows the file size', m%count() == 2)
    call check('find reads the record back', m%find(1, r))
    call check('strings are truncated to the column', r%get('name') == 'a very lon')
    call check('id 0 does not exist', .not. m%find(0, r))
    call check('id past the end does not exist', .not. m%find(3, r))
    call execute_command_line('rm -f database/test_widgets.dat')
  end subroutine test_orm

  subroutine test_kernel()
    type(request_t) :: req
    type(response_t) :: res
    req = fake('GET', '/papers?utm_source=reddit')
    res = kernel_dispatch(req)
    call check('IMPLICIT NONE rejects undeclared inputs with 422', res%status == 422)
    req = fake('GET', '/benchmark?n=8')
    res = kernel_dispatch(req)
    call check('declared inputs pass IMPLICIT NONE', res%status == 200)
    call check('benchmark reports gflops', index(res%body, '"gflops":') > 0)
    req = fake('POST', '/papers')
    res = kernel_dispatch(req)
    call check('POST without CSRF token gets 419', res%status == 419)
    req = fake('GET', '/fortran-90-is-modern')
    res = kernel_dispatch(req)
    call check('unknown route gets 404', res%status == 404)
  end subroutine test_kernel

  subroutine test_orm_update()
    type(model_t) :: m
    type(kv_t), allocatable :: a(:), b(:)
    type(row_t) :: r
    integer :: id, u
    character(len=13) :: raw
    call execute_command_line('mkdir -p database')
    m = model('test_updates', [column('name', 10), column('size', 3)])
    call m%migrate()
    call kv_set(a, 'name', 'first')
    call kv_set(a, 'size', '1')
    id = m%create(a)
    call kv_set(a, 'name', 'second')
    call kv_set(a, 'size', '2')
    id = m%create(a)
    call kv_set(b, 'size', '7')
    call check('update returns true for a live record', m%update(1, b))
    open (newunit=u, file=m%path(), access='stream', form='unformatted', action='read')
    read (u, pos=(1 - 1)*m%recl() + 1) raw
    close (u)
    call check('update rewrites in place at (id-1)*RECL+1', raw == 'first     7  ')
    call check('find after update', m%find(1, r))
    call check('update touches only the given columns', r%get('name') == 'first')
    call check('find the untouched record', m%find(2, r))
    call check('update leaves other records alone', r%get('size') == '2')
    call check('update does not grow the file', m%slots() == 2)
    call check('update of a missing id is false', .not. m%update(3, b))
    call execute_command_line('rm -f database/test_updates.dat')
  end subroutine test_orm_update

  subroutine test_orm_delete()
    type(model_t) :: m
    type(kv_t), allocatable :: a(:)
    type(row_t) :: r
    type(row_t), allocatable :: rows(:)
    integer :: id, n
    call execute_command_line('mkdir -p database')
    m = model('test_deletes', [column('name', 10), column('size', 3)])
    call m%migrate()
    call kv_set(a, 'name', 'one')
    call kv_set(a, 'size', '1')
    id = m%create(a)
    call kv_set(a, 'name', 'two')
    id = m%create(a)
    call check('delete returns true for a live record', m%delete(1))
    call check('find skips a soft-deleted record', .not. m%find(1, r))
    rows = m%all()
    call check('all skips a soft-deleted record', size(rows) == 1 .and. rows(1)%id == 2)
    call check('count ignores soft-deleted records', m%count() == 1)
    inquire (file=m%path(), size=n)
    call check('deleted record keeps its slot and RECL', m%recl() == 13 .and. n == 2*13)
    call check('find after delete still finds id 2', m%find(2, r))
    call check('ids never shift after delete', r%get('name') == 'two')
    call check('delete twice is false', .not. m%delete(1))
    call check('update of a deleted record is false', .not. m%update(1, a))
    call check('create after delete appends a new id', m%create(a) == 3)
    call execute_command_line('rm -f database/test_deletes.dat')
  end subroutine test_orm_delete

  subroutine test_method_spoofing()
    type(request_t) :: req
    type(response_t) :: res
    type(model_t) :: papers
    type(kv_t), allocatable :: a(:)
    type(row_t) :: r
    integer :: id
    call execute_command_line('mkdir -p database; cp -f database/papers.dat database/papers.dat.bak 2>/dev/null')
    papers = model('papers', [column('title', 96), column('author', 48), column('year', 4)])
    call papers%migrate()
    call kv_set(a, 'title', 'Old title')
    call kv_set(a, 'author', 'J. Backus')
    call kv_set(a, 'year', '1957')
    id = papers%create(a)

    req = fake('POST', '/papers/1?_method=PUT&title=New+title')
    res = kernel_dispatch(req)
    call check('spoofed PUT without CSRF token gets 419', res%status == 419)
    req = authed(fake('POST', '/papers/1?_method=PUT&title=New+title&utm_source=x'))
    res = kernel_dispatch(req)
    call check('spoofed PUT still enforces IMPLICIT NONE', res%status == 422)
    req = authed(fake('POST', '/papers/1?_method=put&title=New+title'))
    res = kernel_dispatch(req)
    call check('POST _method=PUT dispatches as PUT', req%method == 'PUT' .and. res%status == 303)
    call check('PUT /papers/{id} redirects to the record', kv_get(res%headers, 'Location') == '/papers/1')
    call check('find after PUT', papers%find(1, r))
    call check('PUT /papers/{id} updates the record', r%get('title') == 'New title')
    call check('PUT /papers/{id} keeps unsent fields', r%get('author') == 'J. Backus' .and. r%get('year') == '1957')
    req = authed(fake('POST', '/papers/1?_method=PUT&year=99999'))
    res = kernel_dispatch(req)
    call check('PUT /papers/{id} validates the year', res%status == 422)
    req = authed(fake('POST', '/papers/1?_method=DELETE'))
    res = kernel_dispatch(req)
    call check('POST _method=DELETE dispatches as DELETE', req%method == 'DELETE' .and. res%status == 303)
    call check('DELETE /papers/{id} redirects to /papers', kv_get(res%headers, 'Location') == '/papers')
    call check('DELETE /papers/{id} soft-deletes', .not. papers%find(1, r) .and. papers%slots() == 1)
    req = authed(fake('DELETE', '/papers/1'))
    res = kernel_dispatch(req)
    call check('DELETE of a deleted record is 404', res%status == 404)
    call execute_command_line('rm -f database/papers.dat; '// &
                              'mv -f database/papers.dat.bak database/papers.dat 2>/dev/null')
  end subroutine test_method_spoofing

  !> A fake request that carries a valid CSRF cookie and the matching _token.
  function authed(r) result(req)
    type(request_t), intent(in) :: r
    type(request_t) :: req
    req = r
    req%csrf_is_new = .false.
    call kv_set(req%input, '_token', req%csrf)
  end function authed

  function fake(method, uri) result(req)
    character(len=*), intent(in) :: method, uri
    type(request_t) :: req
    integer :: q
    req%method = method
    q = index(uri, '?')
    allocate (req%params(0), req%input(0), req%cookies(0))
    if (q > 0) then
      req%path = uri(1:q - 1)
      call parse_pairs(uri(q + 1:), '&', req%input)
    else
      req%path = uri
    end if
    req%body = ''
    req%query = ''
    req%declared = ''
    req%csrf = 'test-token-0123456789abcdef0123456789'
    req%csrf_is_new = .true.
  end function fake

  !> fortisan make:model (WE-1381). Builds the CLI, generates a throwaway model, removes it.
  subroutine test_make_model()
    character(len=*), parameter :: path = 'app/Models/zzmakemodel.f90', out = 'build/make_model.out'
    character(len=:), allocatable :: src, log
    integer :: rc
    call execute_command_line('make -s fortisan >/dev/null 2>&1', exitstat=rc)
    call check('make:model: fortisan builds', rc == 0)
    call execute_command_line('rm -f '//path)

    rc = sh('./fortisan make:model ZzMakeModel --columns=name:64,flops:12')
    src = slurp(path)
    log = slurp(out)
    call check('make:model writes app/Models/zzmakemodel.f90', rc == 0 .and. len(src) > 0)
    call check('make:model module app_models_zzmakemodel', index(src, 'module app_models_zzmakemodel') > 0)
    call check('make:model function returns the model', index(src, 'function zzmakemodel() result(m)') > 0 .and. &
      index(src, "m = model('zzmakemodels', [column('name', 64), column('flops', 12)])") > 0)
    call check('make:model prints RECL (sum of widths)', index(log, 'RECL=76') > 0)
    call check('make:model hints database/migrate.f90', index(log, 'database/migrate.f90') > 0)

    rc = sh('./fortisan make:model ZzMakeModel --columns=name:32')
    call check('make:model refuses to overwrite (exit 1, ERROR)', rc == 1 .and. index(slurp(out), 'ERROR') > 0 &
      .and. slurp(path) == src)
    call execute_command_line('rm -f '//path)

    rc = sh('./fortisan make:model ZzMakeModel --columns=')
    call check('make:model rejects empty --columns', rc == 1 .and. index(slurp(out), 'ERROR') > 0)
    rc = sh('./fortisan make:model ZzMakeModel --columns=name:abc')
    call check('make:model rejects non-integer width', rc == 1 .and. index(slurp(out), 'ERROR') > 0 &
      .and. len(slurp(path)) == 0)

    rc = sh('./fortisan help')
    call check('help lists make:model', index(slurp(out), 'make:model') > 0)
  end subroutine test_make_model

  !> Run a shell command, output to build/make_model.out; returns the exit status.
  integer function sh(cmd)
    character(len=*), intent(in) :: cmd
    call execute_command_line(cmd//' >build/make_model.out 2>&1', exitstat=sh)
  end function sh

  !> Whole file as a string; '' if it does not exist.
  function slurp(path) result(s)
    character(len=*), intent(in) :: path
    character(len=:), allocatable :: s
    integer :: u, n, ios
    s = ''
    open (newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    if (ios /= 0) return
    inquire (unit=u, size=n)
    if (n > 0) then
      deallocate (s)
      allocate (character(len=n) :: s)
      read (u, iostat=ios) s
    end if
    close (u)
  end function slurp

end program test_framework
