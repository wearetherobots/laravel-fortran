! Laravel for FORTRAN — Eloquent 77.
!
! Every table is a file of fixed-width records. Record N lives at byte (N-1)*RECL+1.
! Primary keys start at 1, as Backus intended. Strings longer than their column are truncated,
! as nature intended. A soft-deleted record keeps its slot but is overwritten with NUL bytes,
! so ids never shift and RECL stays the sum of the column widths.
module fv_orm
  use fv_str
  use fv_http, only: kv_t, kv_get, kv_set, kv_has
  implicit none
  private

  public :: column_t, model_t, row_t, column, model

  type :: column_t
    character(len=:), allocatable :: name
    integer :: width = 0
  end type column_t

  type :: row_t
    integer :: id = 0
    type(kv_t), allocatable :: attrs(:)
  contains
    procedure :: get => row_get
  end type row_t

  type :: model_t
    character(len=:), allocatable :: table
    type(column_t), allocatable :: cols(:)
  contains
    procedure :: recl => model_recl
    procedure :: path => model_path
    procedure :: slots => model_slots
    procedure :: count => model_count
    procedure :: find => model_find
    procedure :: all => model_all
    procedure :: create => model_create
    procedure :: update => model_update
    procedure :: delete => model_delete
    procedure :: migrate => model_migrate
  end type model_t

contains

  function column(name, width) result(c)
    character(len=*), intent(in) :: name
    integer, intent(in) :: width
    type(column_t) :: c
    c%name = name
    c%width = width
  end function column

  function model(table, cols) result(m)
    character(len=*), intent(in) :: table
    type(column_t), intent(in) :: cols(:)
    type(model_t) :: m
    m%table = table
    allocate (m%cols, source=cols)
  end function model

  integer function model_recl(self)
    class(model_t), intent(in) :: self
    integer :: i
    model_recl = 0
    do i = 1, size(self%cols)
      model_recl = model_recl + self%cols(i)%width
    end do
  end function model_recl

  function model_path(self) result(p)
    class(model_t), intent(in) :: self
    character(len=:), allocatable :: p
    p = base_path('database/'//self%table//'.dat')
  end function model_path

  !> Drop and recreate the table: an empty file. Migrations have never been simpler.
  subroutine model_migrate(self)
    class(model_t), intent(in) :: self
    integer :: u
    open (newunit=u, file=self%path(), access='stream', form='unformatted', status='replace')
    close (u)
  end subroutine model_migrate

  !> Records in the file, deleted or not. The next id is slots()+1.
  integer function model_slots(self)
    class(model_t), intent(in) :: self
    integer :: n
    logical :: exists
    inquire (file=self%path(), exist=exists, size=n)
    model_slots = 0
    if (exists .and. n > 0) model_slots = n/self%recl()
  end function model_slots

  !> Live records only: soft-deleted ones are not counted, as in Laravel.
  integer function model_count(self)
    class(model_t), intent(in) :: self
    model_count = size(self%all())
  end function model_count

  !> Rewrite only the given columns of record id, in place. False if id is missing or deleted.
  logical function model_update(self, id, attrs)
    class(model_t), intent(in) :: self
    integer, intent(in) :: id
    type(kv_t), allocatable, intent(in) :: attrs(:)
    type(row_t) :: row
    integer :: u, i, pos
    model_update = self%find(id, row)
    if (.not. model_update) return
    pos = (id - 1)*self%recl() + 1
    open (newunit=u, file=self%path(), access='stream', form='unformatted', status='old', &
          action='readwrite')
    do i = 1, size(self%cols)
      if (kv_has(attrs, self%cols(i)%name)) &
        write (u, pos=pos) pad(kv_get(attrs, self%cols(i)%name), self%cols(i)%width)
      pos = pos + self%cols(i)%width
    end do
    close (u)
  end function model_update

  !> Soft delete: blank the slot with NUL bytes. False if id is missing or already deleted.
  logical function model_delete(self, id)
    class(model_t), intent(in) :: self
    integer, intent(in) :: id
    type(row_t) :: row
    integer :: u
    model_delete = self%find(id, row)
    if (.not. model_delete) return
    open (newunit=u, file=self%path(), access='stream', form='unformatted', status='old', &
          action='readwrite')
    write (u, pos=(id - 1)*self%recl() + 1) repeat(char(0), self%recl())
    close (u)
  end function model_delete

  function model_create(self, attrs) result(id)
    class(model_t), intent(in) :: self
    type(kv_t), allocatable, intent(in) :: attrs(:)
    integer :: id, u, i, pos
    character(len=:), allocatable :: rec

    rec = ''
    do i = 1, size(self%cols)
      rec = rec//pad(kv_get(attrs, self%cols(i)%name), self%cols(i)%width)
    end do
    id = self%slots() + 1
    pos = (id - 1)*self%recl() + 1
    open (newunit=u, file=self%path(), access='stream', form='unformatted', status='unknown', &
          action='readwrite')
    write (u, pos=pos) rec
    close (u)
  end function model_create

  logical function model_find(self, id, row)
    class(model_t), intent(in) :: self
    integer, intent(in) :: id
    type(row_t), intent(out) :: row
    integer :: u, i, start, ios
    character(len=:), allocatable :: rec

    model_find = .false.
    if (id < 1 .or. id > self%slots()) return
    allocate (character(len=self%recl()) :: rec)
    open (newunit=u, file=self%path(), access='stream', form='unformatted', status='old', &
          action='read', iostat=ios)
    if (ios /= 0) return
    read (u, pos=(id - 1)*self%recl() + 1, iostat=ios) rec
    close (u)
    if (ios /= 0) return
    if (verify(rec, char(0)) == 0) return ! soft-deleted

    row%id = id
    allocate (row%attrs(0))
    start = 1
    do i = 1, size(self%cols)
      call kv_set(row%attrs, self%cols(i)%name, trim(rec(start:start + self%cols(i)%width - 1)))
      start = start + self%cols(i)%width
    end do
    model_find = .true.
  end function model_find

  function model_all(self) result(rows)
    class(model_t), intent(in) :: self
    type(row_t), allocatable :: rows(:)
    type(row_t) :: r
    integer :: i
    allocate (rows(0))
    do i = 1, self%slots()
      if (self%find(i, r)) rows = [rows, r]
    end do
  end function model_all

  function row_get(self, key) result(v)
    class(row_t), intent(in) :: self
    character(len=*), intent(in) :: key
    character(len=:), allocatable :: v
    if (key == 'id') then
      v = str(self%id)
    else
      v = kv_get(self%attrs, key)
    end if
  end function row_get

end module fv_orm
