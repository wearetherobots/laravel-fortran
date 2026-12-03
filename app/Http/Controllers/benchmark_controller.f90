! The only web framework benchmark measured in GFLOPS.
! Every request multiplies two N x N matrices, because that is what FORTRAN is for.
module app_benchmark_controller
  use, intrinsic :: iso_fortran_env, only: int64
  use fv_str
  use fv_http
  implicit none
  private
  public :: benchmark_run

contains

  subroutine benchmark_run(req, res)
    type(request_t), intent(inout) :: req
    type(response_t), intent(inout) :: res
    real(8), allocatable :: a(:, :), b(:, :), c(:, :)
    integer(int64) :: t0, t1, rate
    character(len=:), allocatable :: raw
    integer :: n, ios
    real(8) :: secs, gflops

    raw = req%get('n', '256')
    read (raw, *, iostat=ios) n
    if (ios /= 0 .or. n < 1 .or. n > 1024) then
      call res%json('{"error":"n must be an INTEGER between 1 and 1024"}', 422)
      return
    end if

    allocate (a(n, n), b(n, n), c(n, n))
    call random_number(a)
    call random_number(b)
    call system_clock(t0, rate)
    c = matmul(a, b)
    call system_clock(t1)
    secs = max(real(t1 - t0, 8)/real(rate, 8), 1d-9)
    gflops = 2d0*real(n, 8)**3/secs/1d9

    call res%json('{"framework":"Laravel for FORTRAN","operation":"matmul","n":'//str(n)// &
                  ',"seconds":'//str(secs, 'F0.6')// &
                  ',"gflops":'//str(gflops, 'F0.3')// &
                  ',"checksum":'//str(sum(c)/real(n, 8)**2, 'F0.6')//'}')
  end subroutine benchmark_run

end module app_benchmark_controller
