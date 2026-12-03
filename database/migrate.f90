! Migrations and seeders, in one program, because linkers are expensive.
program migrate
  use fv_str
  use fv_http, only: kv_t, kv_set
  use fv_orm
  use app_models_paper
  implicit none
  type(model_t) :: papers
  character(len=32) :: arg
  logical :: seed
  integer :: i

  seed = .false.
  do i = 1, command_argument_count()
    call get_command_argument(i, arg)
    if (trim(arg) == '--seed') seed = .true.
  end do

  papers = paper()
  call papers%migrate()
  write (*, '(A)') '  INFO  Migrated: papers (RECL='//str(papers%recl())//')'

  if (seed) then
    call add('The FORTRAN Automatic Coding System', 'J. W. Backus et al.', 1957)
    call add('Equation of State Calculations by Fast Computing Machines', 'N. Metropolis et al.', 1953)
    call add('An Algorithm for the Machine Calculation of Complex Fourier Series', &
             'J. W. Cooley, J. W. Tukey', 1965)
    call add('LINPACK Users'' Guide', 'J. J. Dongarra et al.', 1979)
    call add('Can Programming Be Liberated from the von Neumann Style?', 'J. Backus', 1978)
    write (*, '(A)') '  INFO  Seeded: papers ('//str(papers%count())//' records)'
  end if

contains

  subroutine add(title, author, year)
    character(len=*), intent(in) :: title, author
    integer, intent(in) :: year
    type(kv_t), allocatable :: a(:)
    integer :: id
    call kv_set(a, 'title', title)
    call kv_set(a, 'author', author)
    call kv_set(a, 'year', str(year))
    id = papers%create(a)
  end subroutine add

end program migrate
