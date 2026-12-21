program test_mo_polynomial

  use mo_unittest, only: test_case, test_suite
  use mo_kind,   only: dp, i4
  use mo_polynomial, only: poly_eval, poly_root, poly_order, poly_deriv

  implicit none

  real(dp), parameter, dimension(5) :: p = [1.0_dp, 0.0_dp, 0.0_dp, 1.0_dp, -1.0_dp]
  real(dp), parameter :: x0 = -10.0_dp
  real(dp), parameter :: delta = 1e-14_dp
  real(dp), parameter :: tol=1e-4_dp
  integer(i4), parameter :: max_n=2000_i4
  type(test_suite) :: suite

  call suite%run('polynomial', test_polynomial)
  call suite%finish()

  contains

  !> \brief Check polynomial order, evaluation, differentiation, and roots.
  subroutine test_polynomial(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(1) :: p1
    real(dp), dimension(4) :: p4
    real(dp) :: root
    integer(i4) :: status

    call test%assert_equal(poly_order(p), 4_i4, 'Quartic order')
    call test%assert_equal(poly_order([1.0_dp]), 0_i4, 'Constant order')

    p1 = poly_deriv([1.0_dp])
    call test%assert_close(p1(1), 0.0_dp, tol, 'Constant derivative')

    call test%assert_close(poly_eval(p, 1.5_dp), 5.5625_dp, tol, 'Polynomial evaluation')

    p4 = poly_deriv(p)
    call test%assert_close(poly_eval(p4, 1.5_dp), 14.5_dp, tol, 'Derivative evaluation')

    root = poly_root(p, x0, delta=delta, max_n=max_n, status=status, method=0)
    call test%assert_equal(status, 0_i4, 'Method 0 status')
    if (status == 0_i4) call test%assert_close(root, -1.2207440846057596_dp, tol, 'Method 0 root')

    root = poly_root(p, x0, delta=delta, max_n=max_n, status=status, method=1)
    call test%assert_equal(status, 0_i4, 'Method 1 status')
    if (status == 0_i4) call test%assert_close(root, -1.2207440846057596_dp, tol, 'Method 1 root')

    root = poly_root(p, x0, delta=delta, max_n=max_n, status=status, method=2)
    call test%assert_equal(status, 0_i4, 'Method 2 status')
    if (status == 0_i4) call test%assert_close(root, -1.2207440846057596_dp, tol, 'Method 2 root')

    root = poly_root(p, x0, delta=delta, max_n=max_n, status=status, method=3)
    call test%assert_equal(status, 0_i4, 'Method 3 status')
    if (status == 0_i4) call test%assert_close(root, -1.2207440846057596_dp, tol, 'Method 3 root')

  end subroutine test_polynomial

end program test_mo_polynomial
