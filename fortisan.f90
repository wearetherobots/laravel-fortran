! fortisan — the command line for Laravel for FORTRAN. Artisan, but it can do linear algebra.
program fortisan
  use fv_str
  implicit none
  character(len=256) :: cmd, arg
  character(len=:), allocatable :: root, host, port
  logical :: seed
  integer :: i, status

  root = env('APP_ROOT', env('PWD', '.'))
  if (command_argument_count() == 0) then
    call help()
    stop
  end if
  call get_command_argument(1, cmd)

  select case (trim(cmd))
  case ('serve')
    host = '127.0.0.1'
    port = '8000'
    do i = 2, command_argument_count()
      call get_command_argument(i, arg)
      if (starts_with(arg, '--host=')) host = trim(arg(8:))
      if (starts_with(arg, '--port=')) port = trim(arg(8:))
    end do
    call serve(host, port)
  case ('build')
    call run('make --no-print-directory', status)
  case ('migrate', 'migrate:fresh')
    seed = .false.
    do i = 2, command_argument_count()
      call get_command_argument(i, arg)
      if (trim(arg) == '--seed') seed = .true.
    end do
    if (seed) then
      call run('APP_BASE_PATH='//root//' ./bin/migrate --seed', status)
    else
      call run('APP_BASE_PATH='//root//' ./bin/migrate', status)
    end if
  case ('db:seed')
    call run('APP_BASE_PATH='//root//' ./bin/migrate --seed', status)
  case ('route:list')
    call run('APP_BASE_PATH='//root//' ./public/index.cgi route:list', status)
  case ('make:controller')
    if (command_argument_count() < 2) then
      write (*, '(A)') '  ERROR  Usage: fortisan make:controller Name'
      stop 1
    end if
    call get_command_argument(2, arg)
    call make_controller(trim(arg))
  case ('make:model')
    call make_model()
  case ('test')
    call run('./bin/tests', status)
    if (status == 0) call run('./tests/e2e.sh', status)
    if (status /= 0) error stop 1
  case ('inspire')
    call inspire()
  case ('about')
    call about()
  case ('help', 'list', '--help', '-h')
    call help()
  case default
    write (*, '(A)') '  ERROR  Command "'//trim(cmd)//'" is not defined. Did you mean GOTO?'
    stop 1
  end select

contains

  subroutine run(command, status)
    character(len=*), intent(in) :: command
    integer, intent(out) :: status
    call execute_command_line(command, exitstat=status)
  end subroutine run

  subroutine serve(host, port)
    character(len=*), intent(in) :: host, port
    character(len=:), allocatable :: conf
    character(len=*), parameter :: nl = achar(10)
    integer :: st

    conf = 'server.document-root = "'//root//'/public"'//nl// &
           'server.bind = "'//host//'"'//nl// &
           'server.port = '//port//nl// &
           'server.modules = ("mod_rewrite", "mod_cgi", "mod_setenv", "mod_accesslog")'//nl// &
           'server.errorlog = "'//root//'/storage/logs/lighttpd-error.log"'//nl// &
           'accesslog.filename = "/dev/stderr"'//nl// &
           'index-file.names = ("index.cgi")'//nl// &
           'cgi.assign = (".cgi" => "")'//nl// &
           'setenv.add-environment = ("APP_BASE_PATH" => "'//root//'")'//nl// &
           'url.rewrite-if-not-file = ("^/(.*)$" => "/index.cgi")'//nl// &
           'mimetype.assign = (".css" => "text/css", ".js" => "text/javascript", '// &
           '".svg" => "image/svg+xml", ".png" => "image/png", ".ico" => "image/x-icon")'//nl
    call execute_command_line('mkdir -p '//root//'/storage/logs')
    call write_file(root//'/storage/lighttpd.conf', conf)
    write (*, '(A)') ''
    write (*, '(A)') '  INFO  Server running on [http://'//host//':'//port//'].'
    write (*, '(A)') '        One FORTRAN process per request. Press Ctrl+C to stop.'
    write (*, '(A)') ''
    call run('lighttpd -D -f '//root//'/storage/lighttpd.conf', st)
  end subroutine serve

  subroutine make_controller(name)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: snake, path, src
    character(len=*), parameter :: nl = achar(10)
    integer :: i, c
    logical :: exists

    snake = ''
    do i = 1, len(name)
      c = iachar(name(i:i))
      if (c >= 65 .and. c <= 90 .and. i > 1) snake = snake//'_'
      snake = snake//lower(name(i:i))
    end do
    if (ends_with(snake, '_controller')) snake = snake(1:len(snake) - 11)
    path = 'app/Http/Controllers/'//snake//'_controller.f90'
    inquire (file=path, exist=exists)
    if (exists) then
      write (*, '(A)') '  ERROR  Controller already exists: '//path
      stop 1
    end if
    src = 'module app_'//snake//'_controller'//nl// &
          '  use fv_str'//nl//'  use fv_http'//nl//'  use fv_view'//nl// &
          '  implicit none'//nl//'  private'//nl// &
          '  public :: '//snake//'_index'//nl//nl//'contains'//nl//nl// &
          '  subroutine '//snake//'_index(req, res)'//nl// &
          '    type(request_t), intent(inout) :: req'//nl// &
          '    type(response_t), intent(inout) :: res'//nl// &
          '    call res%html(''<h1>'//name//'</h1><p>''//html_escape(req%path)//''</p>'')'//nl// &
          '  end subroutine '//snake//'_index'//nl//nl// &
          'end module app_'//snake//'_controller'//nl
    call write_file(path, src)
    write (*, '(A)') '  INFO  Controller ['//path//'] created successfully.'
    write (*, '(A)') '        Register it in routes/web.f90:'
    write (*, '(A)') '          use app_'//snake//'_controller'
    write (*, '(A)') '          call route_get(''/'//snake//''', '//snake//'_index, '''//snake//'.index'')'
  end subroutine make_controller

  subroutine make_model()
    character(len=:), allocatable :: name, cols, snake, path, list, item, cname
    character(len=*), parameter :: nl = achar(10)
    character(len=*), parameter :: ident = &
      'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
    logical :: has_cols, exists
    integer :: i, p, c, w, ios, recl

    name = ''
    cols = ''
    has_cols = .false.
    do i = 2, command_argument_count()
      call get_command_argument(i, arg)
      if (starts_with(arg, '--columns=')) then
        cols = trim(arg(11:))
        has_cols = .true.
      else if (name == '') then
        name = trim(arg)
      end if
    end do
    if (name == '' .or. .not. has_cols) call fail('Usage: fortisan make:model Name --columns=name:64,flops:12')
    if (len(cols) == 0) call fail('--columns needs at least one name:width pair')
    ! The name becomes a module identifier and a file path: letters, digits, underscores only.
    c = iachar(name(1:1))
    if (verify(name, ident) /= 0 .or. .not. ((c >= 65 .and. c <= 90) .or. (c >= 97 .and. c <= 122))) &
      call fail('Invalid model name: '//name)
    snake = lower(name)
    path = 'app/Models/'//snake//'.f90'
    inquire (file=path, exist=exists)
    if (exists) call fail('Model already exists: '//path)

    list = ''
    recl = 0
    do while (len(cols) > 0)
      p = index(cols, ',')
      if (p == 0) then
        item = cols
        cols = ''
      else
        item = cols(1:p - 1)
        cols = cols(p + 1:)
      end if
      p = index(item, ':')
      if (p < 2) call fail('Malformed column "'//item//'", expected name:width')
      cname = item(1:p - 1)
      if (verify(cname, ident) /= 0) call fail('Invalid column name: '//cname)
      w = 0
      ios = 1
      if (p < len(item)) then
        if (verify(item(p + 1:), '0123456789') == 0) read (item(p + 1:), *, iostat=ios) w
      end if
      if (ios /= 0 .or. w <= 0) call fail('Width must be a positive integer in "'//item//'"')
      if (len(list) > 0) list = list//', '
      list = list//'column('''//cname//''', '//str(w)//')'
      recl = recl + w
    end do

    call write_file(path, '! '//name//'. The schema is the column widths. Choose wisely.'//nl// &
          'module app_models_'//snake//nl//'  use fv_orm'//nl//'  implicit none'//nl// &
          '  private'//nl//'  public :: '//snake//nl//nl//'contains'//nl//nl// &
          '  function '//snake//'() result(m)'//nl//'    type(model_t) :: m'//nl// &
          '    m = model('''//snake//'s'', ['//list//'])'//nl// &
          '  end function '//snake//nl//nl//'end module app_models_'//snake//nl)
    write (*, '(A)') '  INFO  Model ['//path//'] created successfully (RECL='//str(recl)//').'
    write (*, '(A)') '        Add it to database/migrate.f90:'
    write (*, '(A)') '          use app_models_'//snake
    write (*, '(A)') '          m = '//snake//'(); call m%migrate()'
  end subroutine make_model

  subroutine fail(msg)
    character(len=*), intent(in) :: msg
    write (*, '(A)') '  ERROR  '//msg
    stop 1
  end subroutine fail

  subroutine inspire()
    character(len=72), parameter :: quotes(6) = [character(len=72) :: &
      'Arrays start at 1. Everything else is negotiable.', &
      'IMPLICIT NONE is not a style. It is a moral position.', &
      'Your framework has a virtual DOM. Ours has a COMMON block.', &
      'Premature optimization is the root of all evil. We compiled with -O2.', &
      'The cloud is just someone else''s mainframe.', &
      'Ship confidently. Recompile when necessary.']
    real :: r
    call random_seed()
    call random_number(r)
    write (*, '(A)') ''
    write (*, '(A)') '  "'//trim(quotes(int(r*6) + 1))//'"'
    write (*, '(A)') ''
  end subroutine inspire

  subroutine about()
    write (*, '(A)') ''
    write (*, '(A)') '  Environment ................................................ local'
    write (*, '(A)') '  Framework ....................................... Laravel for FORTRAN'
    write (*, '(A)') '  Version .................................................... 0.1.0'
    write (*, '(A)') '  Language Standard .......................................... F2018'
    write (*, '(A)') '  Array Base ..................................................... 1'
    write (*, '(A)') '  Server ......................................... lighttpd + CGI'
    write (*, '(A)') '  ORM ..................................... Eloquent 77 (fixed-width)'
    write (*, '(A)') ''
  end subroutine about

  subroutine help()
    write (*, '(A)') ''
    write (*, '(A)') '  Laravel for FORTRAN  0.1.0'
    write (*, '(A)') ''
    write (*, '(A)') '  Usage: ./fortisan <command> [options]'
    write (*, '(A)') ''
    write (*, '(A)') '  about             Display basic information about your application'
    write (*, '(A)') '  build             Compile the application (make)'
    write (*, '(A)') '  db:seed           Seed the database with landmark papers'
    write (*, '(A)') '  inspire           Display an inspiring quote'
    write (*, '(A)') '  make:controller   Create a new controller module'
    write (*, '(A)') '  make:model        Create a new model module --columns=name:64,...'
    write (*, '(A)') '  migrate           Run the database migrations [--seed]'
    write (*, '(A)') '  route:list        List all registered routes'
    write (*, '(A)') '  serve             Serve the application [--host=] [--port=]'
    write (*, '(A)') '  test              Run the unit and end-to-end tests'
    write (*, '(A)') ''
  end subroutine help

end program fortisan
