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

end program test_framework
