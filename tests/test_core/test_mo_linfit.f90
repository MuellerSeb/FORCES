program test_mo_linfit

  use mo_unittest, only: test_case, test_suite
  use mo_kind,      only: i4, dp, sp
  use mo_linfit,    only: linfit
  use mo_message,   only: error_message

  implicit none

  integer(i4), parameter :: nn = 100

  type(test_suite) :: suite
  call suite%run('model_i_reference', test_model_i_reference)
  call suite%run('linfit_dp', test_linfit_dp)
  call suite%run('linfit_sp', test_linfit_sp)
  call suite%finish()

contains

  !> \brief Compare regression coefficients and uncertainties to an independent reference.
  subroutine test_model_i_reference(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    ! Independent straight-line calculation: means 2.5 and 3.5, Sxx=5, Sxy=4, and RSS=1.8.
    real(dp), parameter :: x(4) = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]
    real(dp), parameter :: y(4) = [2.0_dp, 3.0_dp, 5.0_dp, 4.0_dp]
    real(dp), parameter :: expected(4) = [2.3_dp, 3.1_dp, 3.9_dp, 4.7_dp]
    real(dp), parameter :: dp_tol = 16.0_dp * epsilon(1.0_dp)
    real(sp), parameter :: sp_tol = 16.0_sp * epsilon(1.0_sp)
    real(dp) :: fit(4), a, b, siga, sigb, chi2
    real(sp) :: fit_sp(4), a_sp, b_sp, siga_sp, sigb_sp, chi2_sp

    fit = linfit(x, y, a=a, b=b, siga=siga, sigb=sigb, chi2=chi2)
    call test%assert_close(fit, expected, dp_tol)
    call test%assert_close(a, 1.5_dp, dp_tol)
    call test%assert_close(b, 0.8_dp, dp_tol)
    call test%assert_close(chi2, 1.8_dp, dp_tol)
    call test%assert_close(siga, sqrt(1.35_dp), dp_tol)
    call test%assert_close(sigb, sqrt(0.18_dp), dp_tol)

    fit = linfit(x, y, sigb=sigb)
    call test%assert_close(fit, expected, dp_tol)
    call test%assert_close(sigb, sqrt(0.18_dp), dp_tol)

    fit_sp = linfit(real(x, sp), real(y, sp), a=a_sp, b=b_sp, siga=siga_sp, sigb=sigb_sp, chi2=chi2_sp)
    call test%assert_close(fit_sp, real(expected, sp), sp_tol)
    call test%assert_close(a_sp, 1.5_sp, sp_tol)
    call test%assert_close(b_sp, 0.8_sp, sp_tol)
    call test%assert_close(chi2_sp, 1.8_sp, sp_tol)
    call test%assert_close(siga_sp, sqrt(1.35_sp), sp_tol)
    call test%assert_close(sigb_sp, sqrt(0.18_sp), sp_tol)
  end subroutine test_model_i_reference

  ! Double precision
  !> \brief Check double-precision regression for both models.
  subroutine test_linfit_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp), dimension(nn) :: xx, yy, yout
    real(dp)  :: a, b, a2, b2, siga, sigb, chi2
    logical   :: model2

    a = 2._dp
    b = 3._dp
    call random_number(xx)
    yy = a + b*xx

    ! model I
    model2 = .false.

    ! fit should be perfect
    yout = linfit(xx, yy, a=a2, b=b2, siga=siga, sigb=sigb, chi2=chi2, model2=model2)
    yout = yout
    call test%assert_less_equal(abs(a-a2), 100._dp*epsilon(1.0_dp), "a difference dp model1")
    call test%assert_less_equal(siga, 100._dp*epsilon(1.0_dp), "sigma a dp model1")
    call test%assert_less_equal(sigb, 100._dp*epsilon(1.0_dp), "sigma b dp model1")
    call test%assert_less_equal(chi2, epsilon(1.0_dp), "chi-square dp model1")

    ! model II
    model2 = .true.
    yout = linfit(xx, yy, a=a2, b=b2, siga=siga, sigb=sigb, chi2=chi2, model2=model2)
    yout = yout
    call test%assert_less_equal(abs(a-a2), 100._dp*epsilon(1.0_dp), "a difference dp model2")
    call test%assert_less_equal(siga, 1.0e-4*a, "sigma a dp model2")
    call test%assert_less_equal(sigb, 1.0e-4*b, "sigma b dp model2")
    call test%assert_less_equal(chi2, epsilon(1.0_dp), "chi-square dp model2")

  end subroutine test_linfit_dp

    ! Single precision
  !> \brief Check single-precision regression for both models.
  subroutine test_linfit_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(sp), dimension(nn) :: sxx, syy, syout
    real(sp)  :: sa, sb, sa2, sb2, ssiga, ssigb, schi2
    logical   :: model2

    sa = 2._sp
    sb = 3._sp
    call random_number(sxx)
    syy = sa + sb*sxx

    ! model I
    model2 = .false.

    ! fit should be perfect
    syout = linfit(sxx, syy, a=sa2, b=sb2, siga=ssiga, sigb=ssigb, chi2=schi2, model2=model2)
    syout = syout
    call test%assert_less_equal(abs(sa-sa2), 100._sp*epsilon(1.0_sp), "diff a sp model1")
    call test%assert_less_equal(ssiga, 100._sp*epsilon(1.0_sp), "sigma a sp model1")
    call test%assert_less_equal(ssigb, 100._sp*epsilon(1.0_sp), "sigma b sp model1")
    call test%assert_less_equal(schi2, epsilon(1.0_sp), "chi-square sp model1")

    ! model II
    model2 = .true.
    syout = linfit(sxx, syy, a=sa2, b=sb2, siga=ssiga, sigb=ssigb, chi2=schi2, model2=model2)
    syout = syout
    call test%assert_less_equal(abs(sa-sa2), 100._sp*epsilon(1.0_sp), "doff a sp model2")
    call test%assert_less_equal(ssiga, 1.0e-3*sa, "sigma a sp model2")
    call test%assert_less_equal(ssigb, 1.0e-3*sb, "sigma b sp model2")
    call test%assert_less_equal(schi2, epsilon(1.0_sp), "chi-square sp model2")

  end subroutine test_linfit_sp

end program test_mo_linfit
