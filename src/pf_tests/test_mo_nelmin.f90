module test_mo_nelmin_cases

  use mo_unittest, only: test_case, test_suite
  use mo_kind,   only: i4, dp
  use mo_nelmin, only: nelmin, nelminxy

  implicit none

  integer(i4), parameter :: n = 2

  integer(i4) :: icount
  integer(i4) :: ifault
  integer(i4) :: kcount
  integer(i4) :: konvge
  integer(i4) :: numres
  real(dp) :: reqmin
  real(dp) :: start(n)
  real(dp) :: step(n)
  real(dp) :: xmin(n)
  real(dp) :: ynewlo
  real(dp) :: xx(1)
  real(dp) :: yy(1)
  real(dp), allocatable :: history(:)
  integer(i4) :: i

  !> tolerance
  real(dp), parameter ::  tt=1.0E-2_dp

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call suite%run('nelmin', test_nelmin)
    call suite%finish()
  end subroutine run_tests

  real(dp) function rosenbrock(x)
    real(dp), dimension(:), intent(in) :: x
    rosenbrock = 100._dp * (x(2) - x(1) ** 2 ) ** 2 + (1._dp - x(1)) ** 2
  end function rosenbrock

  real(dp) function rosenbrockxy(p, x, y)
    real(dp), dimension(:), intent(in) :: p, x, y
    rosenbrockxy = rosenbrock(p)
  end function rosenbrockxy

  !> \brief Minimize the Rosenbrock function with several configurations.
  subroutine test_nelmin(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    start(1:n) = (/ -1.2_dp, 1.0_dp /)
    reqmin = 1.0E-08_dp
    step(1:n) = (/ 1.0_dp, 1.0_dp /)
    konvge = 10
    kcount = 500
    xmin = nelmin( rosenbrock, start, funcmin=ynewlo, varmin=reqmin, step=step, &
      konvge=konvge, maxeval=kcount, neval=icount, numrestart=numres, ierror=ifault, history=history)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 1')

    start(1:n) = (/ -1.2_dp, 1.0_dp /)
    reqmin = 1.0E-08_dp
    step(1:n) = (/ 1.0_dp, 1.0_dp /)
    konvge = 10
    kcount = 500
    xmin = nelmin(rosenbrock, start, varmin=reqmin, step=step, konvge=konvge, maxeval=kcount)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 2')

    start(1:n) = (/ -1.2_dp, 1.0_dp /)
    reqmin = 1.0E-08_dp
    konvge = 10
    kcount = 500
    xmin = nelmin(rosenbrock, start, varmin=reqmin, konvge=konvge, maxeval=kcount)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 3')

    start(1:n) = (/ -1.2_dp, 1.0_dp /)
    konvge = 10
    kcount = 500
    xmin = nelmin(rosenbrock, start, konvge=konvge, maxeval=kcount)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 4')

    start(1:n) = (/ -1.2_dp, 1.0_dp /)
    xmin = nelmin(rosenbrock, start)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 5')

    start(1:n) = (/ -12.0_dp, 10.0_dp /)
    xmin = nelmin(rosenbrock, start)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 6')

    start(1:n) = (/ -12.0_dp, 10.0_dp /)
    xx(1) = 1.0_dp
    yy(1) = 100.0_dp
    xmin = nelminxy(rosenbrockxy, start, xx, yy, neval=icount, history=history)
    call test%assert_close(xmin, [1._dp, 1._dp], tt, 'rosenbrock minimum 7')

  end subroutine test_nelmin

end module test_mo_nelmin_cases

program test_mo_nelmin
  use test_mo_nelmin_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_nelmin
