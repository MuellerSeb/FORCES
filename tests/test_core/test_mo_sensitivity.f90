program test_mo_sensitivity

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, dp
  use mo_sensitivity, only: oat_jacobian, oat_increment, composite_sensitivity, composite_sensitivity_pest, sensitivity_rank, &
                            sens_forward, sens_central, sens_inc_relative, sens_inc_absolute, sens_inc_range
  use mo_optimizee, only: multi_function_optimizee

  implicit none

  type(test_suite) :: suite
  call suite%run('sensitivity_increment', test_sensitivity_increment)
  call suite%run('sensitivity_linear', test_sensitivity_linear)
  call suite%run('sensitivity_quadratic', test_sensitivity_quadratic)
  call suite%run('sensitivity_bounds', test_sensitivity_bounds)
  call suite%run('sensitivity_mask', test_sensitivity_mask)
  call suite%run('sensitivity_nan', test_sensitivity_nan)
  call suite%run('sensitivity_composite', test_sensitivity_composite)
  call suite%finish()

contains

  ! linear objectives: exact derivatives (2, 3, 0) and (1, -1, 0.5)
  subroutine linear(x, f)
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    call count_linear_evaluations()
    f(1) = 2.0_dp * x(1) + 3.0_dp * x(2)
    f(2) = x(1) - x(2) + 0.5_dp * x(3)
  end subroutine linear

  !> \brief Count invocations of the linear objective in these serial test cases.
  subroutine count_linear_evaluations(reset, total)
    logical, optional, intent(in) :: reset !< Reset the number of calls.
    integer(i4), optional, intent(out) :: total !< Return the current number of calls.
    integer(i4), save :: count = 0_i4

    if (present(reset)) then
      if (reset) count = 0_i4
    else if (present(total)) then
      total = count
    else
      count = count + 1_i4
    end if
  end subroutine count_linear_evaluations

  ! quadratic objective: derivative 2x
  subroutine quadratic(x, f)
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    f(1) = x(1)**2
  end subroutine quadratic

  ! fails (NaN) for x(2) > 1.5
  subroutine linear_nan(x, f)
    use, intrinsic :: ieee_arithmetic, only : ieee_value, ieee_quiet_nan
    real(dp), dimension(:), intent(in)  :: x
    real(dp), dimension(:), intent(out) :: f
    call linear(x, f)
    if (x(2) > 1.5_dp) f = ieee_value(1.0_dp, ieee_quiet_nan)
  end subroutine linear_nan

  !> \brief Check relative, absolute, and range-based sensitivity increments.
  subroutine test_sensitivity_increment(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    ! relative
    call test%assert_close(oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), 0.02_dp, 1.0e-14_dp)
    call test%assert_close(oat_increment(-2.0_dp, -5.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), 0.02_dp, 1.0e-14_dp)
    ! relative with lower bound of the increment
    call test%assert_close(oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.05_dp), 0.05_dp, 1.0e-14_dp)
    ! relative for value 0: range increment
    call test%assert_close(oat_increment(0.0_dp, 0.0_dp, 10.0_dp, sens_inc_relative, 0.01_dp, 0.0_dp), 0.1_dp, 1.0e-14_dp)
    ! absolute and range
    call test%assert_close(oat_increment(2.0_dp, 0.0_dp, 10.0_dp, sens_inc_absolute, 0.3_dp, 0.0_dp), 0.3_dp, 1.0e-14_dp)
    call test%assert_close(oat_increment(2.0_dp, 1.0_dp, 6.0_dp, sens_inc_range, 0.1_dp, 0.0_dp), 0.5_dp, 1.0e-14_dp)
    ! never larger than the range
    call test%assert_close(oat_increment(2.0_dp, 1.5_dp, 2.5_dp, sens_inc_absolute, 3.0_dp, 0.0_dp), 1.0_dp, 1.0e-14_dp)
  end subroutine test_sensitivity_increment

  !> \brief Check evaluation counts and finite differences for linear objectives.
  subroutine test_sensitivity_linear(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    integer(i4) :: ne, n_calls
    real(dp), parameter :: t = 1.0e-8_dp

    obj%func_pointer => linear
    pbase = [1.0_dp, 2.0_dp, -1.0_dp]
    prange(:, 1) = [-10.0_dp, -10.0_dp, -10.0_dp]
    prange(:, 2) = [10.0_dp, 10.0_dp, 10.0_dp]

    ! central differences: 1 + 2*3 evaluations
    call count_linear_evaluations(reset=.true.)
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central, neval=ne)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_equal(ne, 7)
    call count_linear_evaluations(total=n_calls)
    call test%assert_equal(n_calls, 7)
    call test%assert_close((jac(1, :)), [2.0_dp, 3.0_dp, 0.0_dp], t)
    call test%assert_close((jac(2, :)), [1.0_dp, -1.0_dp, 0.5_dp], t)

    ! forward differences: 1 + 3 evaluations
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_forward, neval=ne)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_equal(ne, 4)
    call test%assert_close((jac(1, :)), [2.0_dp, 3.0_dp, 0.0_dp], t)
    call test%assert_close((jac(2, :)), [1.0_dp, -1.0_dp, 0.5_dp], t)

    ! absolute and range increments
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, inctyp=sens_inc_absolute, derinc=0.5_dp)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_close((jac(2, :)), [1.0_dp, -1.0_dp, 0.5_dp], t)
    call oat_jacobian(obj, 2_i4, pbase, prange, jac, inctyp=sens_inc_range, derinc=0.05_dp)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_close((jac(1, :)), [2.0_dp, 3.0_dp, 0.0_dp], t)
  end subroutine test_sensitivity_linear

  !> \brief Compare central and forward differences for a quadratic objective.
  subroutine test_sensitivity_quadratic(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(multi_function_optimizee) :: obj
    real(dp), dimension(1) :: pbase
    real(dp), dimension(1, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac, fplus, fminus
    real(dp), dimension(:), allocatable :: fbase, pplus, pminus

    obj%func_pointer => quadratic
    pbase = [3.0_dp]
    prange(1, :) = [0.0_dp, 10.0_dp]

    ! central differences are exact for a quadratic: 2x
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      fbase=fbase, fplus=fplus, fminus=fminus, pplus=pplus, pminus=pminus)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(fbase), "fbase allocated")
    if (.not. allocated(fbase)) return
    call test%assert_true(allocated(fplus), "fplus allocated")
    if (.not. allocated(fplus)) return
    call test%assert_true(allocated(fminus), "fminus allocated")
    if (.not. allocated(fminus)) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_close(jac(1, 1), 6.0_dp, 1.0e-10_dp)
    call test%assert_close(fbase(1), 9.0_dp, 1.0e-12_dp)
    call test%assert_close(pplus(1), 3.1_dp, 1.0e-12_dp)
    call test%assert_close(pminus(1), 2.9_dp, 1.0e-12_dp)
    call test%assert_close(fplus(1, 1), 3.1_dp**2, 1.0e-12_dp)
    call test%assert_close(fminus(1, 1), 2.9_dp**2, 1.0e-12_dp)

    ! forward differences: 2x + h
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=0.1_dp)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_close(jac(1, 1), 6.1_dp, 1.0e-10_dp)
  end subroutine test_sensitivity_quadratic

  !> \brief Check one-sided differences and clamping near parameter bounds.
  subroutine test_sensitivity_bounds(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(multi_function_optimizee) :: obj
    real(dp), dimension(1) :: pbase
    real(dp), dimension(1, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    real(dp), dimension(:), allocatable :: pplus, pminus
    integer(i4) :: ne

    obj%func_pointer => quadratic
    prange(1, :) = [0.0_dp, 3.0_dp]

    ! forward at the upper bound: backward difference 2x - h
    pbase = [3.0_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus, neval=ne)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_close(jac(1, 1), 5.9_dp, 1.0e-10_dp)
    call test%assert_close(pplus(1), 3.0_dp, 1.0e-12_dp)
    call test%assert_close(pminus(1), 2.9_dp, 1.0e-12_dp)
    call test%assert_equal(ne, 2)

    ! central at the upper bound: one-sided, base run reused (1 + 1 evaluations)
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus, neval=ne)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_close(jac(1, 1), 5.9_dp, 1.0e-10_dp)
    call test%assert_equal(ne, 2)

    ! central near the lower bound: cut at the bound, (f(p+h) - f(0)) / (p + h)
    pbase = [0.05_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_central, inctyp=sens_inc_absolute, derinc=0.1_dp, &
                      pplus=pplus, pminus=pminus)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_close(pminus(1), 0.0_dp, 1.0e-12_dp)
    call test%assert_close(pplus(1), 0.15_dp, 1.0e-12_dp)
    call test%assert_close(jac(1, 1), 0.15_dp, 1.0e-10_dp)

    ! forward: pbase + h would round to just above the upper bound; the endpoint is clamped
    pbase = [-1.0_dp]
    prange(1, :) = [-1.0_dp, 0.1_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=1.1_dp, &
                      pplus=pplus, pminus=pminus)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_less_equal(pplus(1), 0.1_dp)
    call test%assert_close(pminus(1), -1.0_dp, 0.0_dp)
    prange(1, :) = [0.0_dp, 3.0_dp]

    ! forward, increment larger than both sides: farther bound
    pbase = [1.0_dp]
    call oat_jacobian(obj, 1_i4, pbase, prange, jac, forcen=sens_forward, inctyp=sens_inc_absolute, derinc=2.5_dp, &
                      pplus=pplus, pminus=pminus)
    if (.not. check_jacobian(test, jac, [1, 1])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_true(allocated(pminus), "pminus allocated")
    if (.not. allocated(pminus)) return
    call test%assert_close(pplus(1), 3.0_dp, 1.0e-12_dp)
    call test%assert_close(pminus(1), 1.0_dp, 1.0e-12_dp)
    call test%assert_close(jac(1, 1), 4.0_dp, 1.0e-10_dp)
  end subroutine test_sensitivity_bounds

  !> \brief Check that insensitive parameters are skipped according to the mask.
  subroutine test_sensitivity_mask(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    real(dp), dimension(:), allocatable :: pplus
    integer(i4) :: ne

    obj%func_pointer => linear
    pbase = [1.0_dp, 2.0_dp, -1.0_dp]
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp
    ! the masked-out parameter may even have an invalid range
    prange(2, :) = [5.0_dp, 5.0_dp]

    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central, mask=[.true., .false., .true.], &
                      pplus=pplus, neval=ne)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_true(allocated(pplus), "pplus allocated")
    if (.not. allocated(pplus)) return
    call test%assert_equal(ne, 5)
    call test%assert_close(jac(1, 2), 0.0_dp, 0.0_dp)
    call test%assert_close(jac(2, 2), 0.0_dp, 0.0_dp)
    call test%assert_close(pplus(2), 2.0_dp, 0.0_dp)
    call test%assert_close(jac(:, 1), [2.0_dp, 1.0_dp], 1.0e-8_dp)
  end subroutine test_sensitivity_mask

  !> \brief Check how nonfinite perturbations affect the sensitivity ranking.
  subroutine test_sensitivity_nan(test)
    use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(multi_function_optimizee) :: obj
    real(dp), dimension(3) :: pbase
    real(dp), dimension(3, 2) :: prange
    real(dp), dimension(:, :), allocatable :: jac
    integer, dimension(3) :: rank

    obj%func_pointer => linear_nan
    pbase = [1.0_dp, 1.5_dp, -1.0_dp]
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp

    call oat_jacobian(obj, 2_i4, pbase, prange, jac, forcen=sens_central)
    if (.not. check_jacobian(test, jac, [2, 3])) return
    call test%assert_true(all(ieee_is_finite(jac(:, 1))))
    call test%assert_false(all(ieee_is_finite(jac(:, 2))))
    call test%assert_true(all(ieee_is_finite(jac(:, 3))))
    rank = sensitivity_rank(composite_sensitivity(jac))
    call test%assert_equal(rank, [1, 0, 2])
  end subroutine test_sensitivity_nan

  !> \brief Check weighted, scaled, and ranked composite sensitivities.
  subroutine test_sensitivity_composite(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(2, 3) :: jac
    real(dp), dimension(3) :: css
    integer, dimension(3) :: rank

    jac(1, :) = [2.0_dp, 3.0_dp, 0.0_dp]
    jac(2, :) = [1.0_dp, -1.0_dp, 0.5_dp]

    ! css = sqrt(mean(J**2))
    css = composite_sensitivity(jac)
    call test%assert_close(css, [sqrt(2.5_dp), sqrt(5.0_dp), sqrt(0.125_dp)], 1.0e-12_dp)
    ! scaled by parameter values
    css = composite_sensitivity(jac, scale=[1.0_dp, 2.0_dp, 4.0_dp])
    call test%assert_close(css, [sqrt(2.5_dp), 2.0_dp * sqrt(5.0_dp), 4.0_dp * sqrt(0.125_dp)], 1.0e-12_dp)
    ! weights: objective with weight 0 does not count
    css = composite_sensitivity(jac, weights=[0.0_dp, 1.0_dp])
    call test%assert_close(css, [1.0_dp, 1.0_dp, 0.5_dp], 1.0e-12_dp)

    ! PEST *.sen: sqrt(sum(J**2)) / m, unscaled
    css = composite_sensitivity_pest(jac)
    call test%assert_close(css, [sqrt(5.0_dp) / 2.0_dp, sqrt(10.0_dp) / 2.0_dp, 0.25_dp], 1.0e-12_dp)
    css = composite_sensitivity_pest(jac, weights=[2.0_dp, 0.0_dp])
    call test%assert_close(css, [4.0_dp, 6.0_dp, 0.0_dp], 1.0e-12_dp)

    ! ranks: 1 = most sensitive, ties keep the order, masked parameters 0
    rank = sensitivity_rank([1.0_dp, 3.0_dp, 2.0_dp])
    call test%assert_equal(rank, [3, 1, 2])
    rank = sensitivity_rank([1.0_dp, 1.0_dp, 2.0_dp])
    call test%assert_equal(rank, [2, 3, 1])
    rank = sensitivity_rank([1.0_dp, 3.0_dp, 2.0_dp], mask=[.true., .false., .true.])
    call test%assert_equal(rank, [2, 0, 1])
  end subroutine test_sensitivity_composite

  !> \brief Check the shape before indexing a returned Jacobian.
  logical function check_jacobian(test, jac, extents) result(valid)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable, intent(in) :: jac(:,:) !< Returned Jacobian.
    integer, intent(in) :: extents(2) !< Expected objective and parameter counts.

    valid = allocated(jac)
    call test%assert_true(valid, "Jacobian allocated")
    if (.not. valid) return
    call test%assert_equal(shape(jac), extents, "Jacobian shape")
    valid = all(shape(jac) == extents)
  end function check_jacobian

end program test_mo_sensitivity
