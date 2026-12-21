program test_mo_errormeasures

  use mo_unittest, only: test_case, test_suite
  use mo_kind         , only: i4, sp, dp
  use mo_errormeasures, only: BIAS, KGE, KGEnocorr, KGEprime, KGEnp, KGEweighted, JDKGE, JDKGEweighted, &
                            LNNSE, MAE, MSE, NSE, wNSE, RMSE, SAE, SPAEF, SSE, CA
  use mo_moment, only: stddev, average

  implicit none

  real(dp), parameter :: t_dp = 2.e-4_dp
  real(sp), parameter :: t_sp = 2.e-4_sp

  !> \brief Reference fields and masks owned by one metric test.
  type :: metric_fixture
    real(dp) :: vec1(54), vec2(54)
    real(dp) :: arr1(9,6,8), arr2(9,6,8)
    logical :: maskvec(54), mask(9,6,8)
  end type metric_fixture

  type(test_suite) :: suite
  call suite%run('error_bias', test_error_bias)
  call suite%run('error_kge', test_error_kge)
  call suite%run('error_kgenocorr', test_error_kgenocorr)
  call suite%run('error_kgeprime', test_error_kgeprime)
  call suite%run('error_kgenp', test_error_kgenp)
  call suite%run('error_kgenp_ties', test_error_kgenp_ties)
  call suite%run('error_kgeweighted', test_error_kgeweighted)
  call suite%run('error_jdkge', test_error_jdkge)
  call suite%run('error_jdkgeweighted', test_error_jdkgeweighted)
  call suite%run('error_mae', test_error_mae)
  call suite%run('error_mse', test_error_mse)
  call suite%run('error_nse', test_error_nse)
  call suite%run('error_wnse', test_error_wnse)
  call suite%run('error_sae', test_error_sae)
  call suite%run('error_sse', test_error_sse)
  call suite%run('error_rmse', test_error_rmse)
  call suite%run('error_lnnse', test_error_lnnse)
  call suite%run('error_spaef', test_error_spaef)
  call suite%run('error_ca', test_error_ca)
  call suite%finish()

contains

  !> \brief Read the reference grids and prepare the test inputs.
  logical function load_fixture(test, data) result(loaded)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture), intent(out) :: data !< Reference values and masks.
    integer(i4) :: i, j, k
    integer :: unit, status
    character(200) :: detail

    loaded = .false.
    open(newunit=unit, file='./files/field_maskf90.dat', action='read', status='old', iostat=status, iomsg=detail)
    if (status /= 0) then
      call test%assert_equal(status, 0, 'open mask fixture: ' // trim(detail))
      return
    end if
    read_mask: do k = 1, size(data%mask, dim=3)
      do i = 1, size(data%mask, dim=1)
        read(unit, *, iostat=status, iomsg=detail) (data%mask(i,j,k), j=1, size(data%mask, dim=2))
        if (status /= 0) exit read_mask
      end do
    end do read_mask
    close(unit)
    if (status /= 0) then
      call test%assert_equal(status, 0, 'read mask fixture: ' // trim(detail))
      return
    end if

    open(newunit=unit, file='./files/field.dat', action='read', status='old', iostat=status, iomsg=detail)
    if (status /= 0) then
      call test%assert_equal(status, 0, 'open field fixture: ' // trim(detail))
      return
    end if
    read_field: do k = 1, size(data%arr1, dim=3)
      do i = 1, size(data%arr1, dim=1)
        read(unit, *, iostat=status, iomsg=detail) (data%arr1(i,j,k), j=1, size(data%arr1, dim=2))
        if (status /= 0) exit read_field
      end do
      data%arr2(:,:,k) = data%arr1(:,:,k) + real(k, dp) / 5.0_dp
    end do read_field
    close(unit)
    if (status /= 0) then
      call test%assert_equal(status, 0, 'read field fixture: ' // trim(detail))
      return
    end if

    data%vec1 = reshape(data%arr1(:,:,1), [size(data%vec1)])
    data%vec2 = reshape(data%arr1(:,:,2), [size(data%vec2)])
    data%maskvec = reshape(data%mask(:,:,1), [size(data%maskvec)])
    loaded = .true.
  end function load_fixture

  ! Test Bias (order: sp-dp, 1D-2D-3D)
  !> \brief Check bias across kinds and ranks, with and without a mask.
  subroutine test_error_bias(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(BIAS(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 1.4353_sp, t_sp)
    call test%assert_close(BIAS(data%vec1, data%vec2, mask=data%maskvec), 1.4353_dp, t_dp)
    call test%assert_close(BIAS(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 2.0813_sp, t_sp)
    call test%assert_close(BIAS(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 2.0813_dp, t_dp)
    call test%assert_close(BIAS(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.9097_sp, t_sp)
    call test%assert_close(BIAS(data%arr1, data%arr2, mask=data%mask), 0.9097_dp, t_dp)

    ! Without mask
    call test%assert_close(BIAS(real(data%vec1, sp), real(data%vec2, sp)), -1.4040_sp, t_sp)
    call test%assert_close(BIAS(data%vec1, data%vec2), -1.4040_dp, t_dp)
    call test%assert_close(BIAS(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.5995_sp, t_sp)
    call test%assert_close(BIAS(data%arr1(:,:,1), data%arr2(:,:,4)), -0.5995_dp, t_dp)
    call test%assert_close(BIAS(real(data%arr1, sp), real(data%arr2, sp)), 0.9000_sp, t_sp)
    call test%assert_close(BIAS(data%arr1, data%arr2), 0.9000_dp, t_dp)

  end subroutine test_error_bias

  ! Test KGE (order: sp-dp, 1D-2D-3D)
  !> \brief Check Kling–Gupta efficiency across kinds and ranks.
  subroutine test_error_kge(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(KGE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.1783_sp, t_sp)
    call test%assert_close(KGE(data%vec1, data%vec2, mask=data%maskvec), 0.1783_dp, t_dp)
    call test%assert_close(KGE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), -0.4730_sp, t_sp)
    call test%assert_close(KGE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -0.4730_dp, t_dp)
    call test%assert_close(KGE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.7631_sp, t_sp)
    call test%assert_close(KGE(data%arr1, data%arr2, mask=data%mask), 0.7631_dp, t_dp)

    ! Without mask
    call test%assert_close(KGE(real(data%vec1, sp), real(data%vec2, sp)), -0.1305_sp, t_sp)
    call test%assert_close(KGE(data%vec1, data%vec2), -0.1305_dp, t_dp)
    call test%assert_close(KGE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.4589_sp, t_sp)
    call test%assert_close(KGE(data%arr1(:,:,1), data%arr2(:,:,4)), -0.4589_dp, t_dp)
    call test%assert_close(KGE(real(data%arr1, sp), real(data%arr2, sp)), 0.8306_sp, t_sp)
    call test%assert_close(KGE(data%arr1, data%arr2), 0.8306_dp, t_dp)

  end subroutine test_error_kge

  ! Test KGEnocorr (order: sp-dp, 1D-2D-3D)
  !> \brief Check Kling–Gupta efficiency without the correlation term.
  subroutine test_error_kgenocorr(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(KGEnocorr(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.3867_sp, t_sp)
    call test%assert_close(KGEnocorr(data%vec1, data%vec2, mask=data%maskvec), 0.3867_dp, t_dp)
    call test%assert_close(KGEnocorr(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), &
      -0.0224_sp, t_sp)
    call test%assert_close(KGEnocorr(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -0.0224_dp, t_dp)
    call test%assert_close(KGEnocorr(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.7631_sp, t_sp)
    call test%assert_close(KGEnocorr(data%arr1, data%arr2, mask=data%mask), 0.7631_dp, t_dp)

    ! Without mask
    call test%assert_close(KGEnocorr(real(data%vec1, sp), real(data%vec2, sp)), 0.5066_sp, t_sp)
    call test%assert_close(KGEnocorr(data%vec1, data%vec2), 0.5066_dp, t_dp)
    call test%assert_close(KGEnocorr(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 0.0887_sp, t_sp)
    call test%assert_close(KGEnocorr(data%arr1(:,:,1), data%arr2(:,:,4)), 0.0887_dp, t_dp)
    call test%assert_close(KGEnocorr(real(data%arr1, sp), real(data%arr2, sp)), 0.8307_sp, t_sp)
    call test%assert_close(KGEnocorr(data%arr1, data%arr2), 0.8307_dp, t_dp)

  end subroutine test_error_kgenocorr

  ! Test KGEprime (order: sp-dp, 1D-2D-3D)
  !> \brief Check modified Kling–Gupta efficiency across kinds and ranks.
  subroutine test_error_kgeprime(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(KGEprime(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.2861_sp, t_sp)
    call test%assert_close(KGEprime(data%vec1, data%vec2, mask=data%maskvec), 0.2861_dp, t_dp)
    call test%assert_close(KGEprime(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), &
      -0.5216_sp, t_sp)
    call test%assert_close(KGEprime(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -0.5216_dp, t_dp)
    call test%assert_close(KGEprime(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.8379_sp, t_sp)
    call test%assert_close(KGEprime(data%arr1, data%arr2, mask=data%mask), 0.8379_dp, t_dp)

    ! Without mask
    call test%assert_close(KGEprime(real(data%vec1, sp), real(data%vec2, sp)), -0.0745_sp, t_sp)
    call test%assert_close(KGEprime(data%vec1, data%vec2), -0.0745_dp, t_dp)
    call test%assert_close(KGEprime(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.4522_sp, t_sp)
    call test%assert_close(KGEprime(data%arr1(:,:,1), data%arr2(:,:,4)), -0.4522_dp, t_dp)
    call test%assert_close(KGEprime(real(data%arr1, sp), real(data%arr2, sp)), 0.8649_sp, t_sp)
    call test%assert_close(KGEprime(data%arr1, data%arr2), 0.8649_dp, t_dp)

  end subroutine test_error_kgeprime

  ! Test KGEnp (order: sp-dp, 1D-2D-3D)
  !> \brief Check nonparametric Kling–Gupta efficiency across kinds and ranks.
  subroutine test_error_kgenp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(KGEnp(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.2919_sp, t_sp)
    call test%assert_close(KGEnp(data%vec1, data%vec2, mask=data%maskvec), 0.2919_dp, t_dp)
    call test%assert_close(KGEnp(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), -0.2651_sp, t_sp)
    call test%assert_close(KGEnp(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -0.2651_dp, t_dp)
    call test%assert_close(KGEnp(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.8379_sp, t_sp)
    call test%assert_close(KGEnp(data%arr1, data%arr2, mask=data%mask), 0.8379_dp, t_dp)

    ! Without mask
    call test%assert_close(KGEnp(real(data%vec1, sp), real(data%vec2, sp)), -0.0533_sp, t_sp)
    call test%assert_close(KGEnp(data%vec1, data%vec2), -0.0533_dp, t_dp)
    call test%assert_close(KGEnp(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.1820_sp, t_sp)
    call test%assert_close(KGEnp(data%arr1(:,:,1), data%arr2(:,:,4)), -0.1820_dp, t_dp)
    call test%assert_close(KGEnp(real(data%arr1, sp), real(data%arr2, sp)), 0.8667_sp, t_sp)
    call test%assert_close(KGEnp(data%arr1, data%arr2), 0.8667_dp, t_dp)

  end subroutine test_error_kgenp

  ! Test KGEnp with tied values (e.g. repeated zero flows): Spearman correlation
  ! must use averaged (midrank) ranks, not raw sort-order ranks.
  !> \brief Check nonparametric Kling–Gupta efficiency for tied observations.
  subroutine test_error_kgenp_ties(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp), dimension(3) :: xt, yt
    real(dp), dimension(4) :: xt2, yt2

    xt = (/ 1.0_dp, 1.0_dp, 2.0_dp /)
    ! yt ends on a tied pair, so its tie run reaches the very last position -
    ! this exercises the tie-scan boundary that must never read past the array
    yt = (/ 1.0_dp, 2.0_dp, 2.0_dp /)

    call test%assert_close(KGEnp(real(xt, sp), real(yt, sp)), 0.4212_sp, t_sp)
    call test%assert_close(KGEnp(xt, yt), 0.4212_dp, t_dp)

    ! Same boundary case, but with a longer tie run (three tied values instead
    ! of two) ending at the last position
    xt2 = (/ 1.0_dp, 2.0_dp, 2.0_dp, 2.0_dp /)
    yt2 = (/ 4.0_dp, 3.0_dp, 2.0_dp, 1.0_dp /)

    call test%assert_close(KGEnp(real(xt2, sp), real(yt2, sp)), -0.8301_sp, t_sp)
    call test%assert_close(KGEnp(xt2, yt2), -0.8301_dp, t_dp)

  end subroutine test_error_kgenp_ties

  ! Test KGEweighted (order: sp-dp, 1D-2D-3D)
  ! Default weights (sr=salpha=sbeta=1.0) must reduce exactly to KGE, so the
  ! reference values below intentionally match test_error_kge() above.
  !> \brief Check weighted Kling–Gupta efficiency.
  subroutine test_error_kgeweighted(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask, default weights
    call test%assert_close(KGEweighted(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.1783_sp, t_sp)
    call test%assert_close(KGEweighted(data%vec1, data%vec2, mask=data%maskvec), 0.1783_dp, t_dp)
    call test%assert_close(KGEweighted(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), &
      -0.4730_sp, t_sp)
    call test%assert_close(KGEweighted(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -0.4730_dp, t_dp)
    call test%assert_close(KGEweighted(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.7631_sp, t_sp)
    call test%assert_close(KGEweighted(data%arr1, data%arr2, mask=data%mask), 0.7631_dp, t_dp)

    ! Without mask, default weights
    call test%assert_close(KGEweighted(real(data%vec1, sp), real(data%vec2, sp)), -0.1305_sp, t_sp)
    call test%assert_close(KGEweighted(data%vec1, data%vec2), -0.1305_dp, t_dp)
    call test%assert_close(KGEweighted(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.4589_sp, t_sp)
    call test%assert_close(KGEweighted(data%arr1(:,:,1), data%arr2(:,:,4)), -0.4589_dp, t_dp)
    call test%assert_close(KGEweighted(real(data%arr1, sp), real(data%arr2, sp)), 0.8306_sp, t_sp)
    call test%assert_close(KGEweighted(data%arr1, data%arr2), 0.8306_dp, t_dp)

    ! With mask, non-default weight on the variability (alpha) term: must differ from KGE
    call test%assert_close(KGEweighted(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec, salpha=2.0_sp), &
      -0.0842_sp, t_sp)
    call test%assert_close(KGEweighted(data%vec1, data%vec2, mask=data%maskvec, salpha=2.0_dp), -0.0842_dp, t_dp)

  end subroutine test_error_kgeweighted

  ! Test JDKGE (order: sp-dp, 1D only; default dt=daily)
  !> \brief Check the Jensen–Shannon information term and efficiency scores.
  subroutine test_error_jdkge(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data
    real(dp), dimension(10) :: xc, yc
    real(dp), dimension(20) :: xd, yd1, yd2
    integer(i4) :: k

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(JDKGE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.0709_sp, t_sp)
    call test%assert_close(JDKGE(data%vec1, data%vec2, mask=data%maskvec), 0.0709_dp, t_dp)

    ! Without mask
    call test%assert_close(JDKGE(real(data%vec1, sp), real(data%vec2, sp)), -0.1564_sp, t_sp)
    call test%assert_close(JDKGE(data%vec1, data%vec2), -0.1564_dp, t_dp)

    ! Both series equal, non-zero constants: every valid log-value collapses
    ! to one point, so the JSD histogram would see a zero-width range (jsd=0,
    ! guarded separately). Zero variance also makes the correlation and CV-
    ! ratio terms undefined (0/0), and zero variance here coincides with
    ! equal, matching means (beta=1 trivially). Following Knoben et al.
    ! (2019, HESS, doi:10.5194/hess-23-4323-2019), the correlation is treated
    ! as r=0 (a constant series carries no fluctuation to correlate against);
    ! the CV-ratio is treated as gamma=1 (no variability in either series, so
    ! no mismatch to report). This used to crash under strict FP-exception
    ! trapping (e.g. NAG) on the 0/0 divisions; it now evaluates cleanly to a
    ! well-defined, finite, distinctly-bad-but-not-NaN score.
    xc = 5.0_dp
    yc = 5.0_dp
    call test%assert_close(JDKGE(real(xc, sp), real(yc, sp)), 0.0_sp, t_sp)
    call test%assert_close(JDKGE(xc, yc), 0.0_dp, t_dp)

    ! Both series entirely zero: no positive value exists in either series to
    ! build an epsilon or take a logarithm from (jsd=0, guarded separately).
    ! Same zero-variance corner case as above, plus the mean-ratio (beta) term
    ! is also 0/0 here (both means exactly zero); treated as beta=1 (both
    ! exactly zero mean, so no bias to report). This used to crash
    ! (jsd_log2_dp: all values are zero, cannot take logarithm, plus the same
    ! FP-exception issue as above); it now evaluates cleanly too.
    xc = 0.0_dp
    yc = 0.0_dp
    call test%assert_close(JDKGE(real(xc, sp), real(yc, sp)), 0.0_sp, t_sp)
    call test%assert_close(JDKGE(xc, yc), 0.0_dp, t_dp)

    ! JDKGE's whole reason to exist beyond KGEprime is catching a mismatch in
    ! the log-flow *distribution shape* that correlation/CV-ratio/bias-ratio
    ! alone cannot see. xd/yd1 is a clean straight-line pair (yd1 = xd*1.05).
    ! yd2 shares yd1's mean, standard deviation, and mean-ratio (beta) exactly
    ! by construction, and stays a monotonic function of xd's rank order, but
    ! its values are pulled toward two extremes (a "bathtub" shape) instead of
    ! spread out like yd1's - a different distribution shape with the same
    ! first two moments. KGEprime, which only sees correlation/CV-ratio/mean-
    ! ratio, should barely move between the two; JDKGE, which also sees the
    ! JSD term, should drop noticeably more.
    xd = (/ (real(10 + k, dp), k = 1, 20) /)
    yd1 = xd * 1.05_dp
    yd2 = (/ &
            13.9909_dp, 14.2382_dp, 14.5067_dp, 14.8016_dp, 15.1303_dp, &
            15.5039_dp, 15.9411_dp, 16.4773_dp, 17.1945_dp, 18.4104_dp, &
            24.6396_dp, 25.8555_dp, 26.5727_dp, 27.1089_dp, 27.5461_dp, &
            27.9197_dp, 28.2484_dp, 28.5433_dp, 28.8118_dp, 29.0591_dp /)

    call test%assert_close(KGEprime(real(xd, sp), real(yd1, sp)), 0.9500_sp, t_sp)
    call test%assert_close(KGEprime(xd, yd1), 0.9500_dp, t_dp)
    call test%assert_close(KGEprime(real(xd, sp), real(yd2, sp)), 0.9306_sp, t_sp)
    call test%assert_close(KGEprime(xd, yd2), 0.9306_dp, t_dp)

    call test%assert_close(JDKGE(real(xd, sp), real(yd1, sp)), 0.8121_sp, t_sp)
    call test%assert_close(JDKGE(xd, yd1), 0.8121_dp, t_dp)
    call test%assert_close(JDKGE(real(xd, sp), real(yd2, sp)), 0.6281_sp, t_sp)
    call test%assert_close(JDKGE(xd, yd2), 0.6281_dp, t_dp)

    ! The actual point: KGEprime moves by less than 0.03 between the two,
    ! JDKGE moves by more than 0.15 - JDKGE is far more sensitive to the
    ! distribution-shape mismatch than KGEprime is.
    call test%assert_true(abs(KGEprime(xd, yd1) - KGEprime(xd, yd2)) < 0.03_dp)
    call test%assert_true((JDKGE(xd, yd1) - JDKGE(xd, yd2)) > 0.15_dp)

  end subroutine test_error_jdkge

  ! Test JDKGEweighted (order: sp-dp, 1D only; default dt=daily, default weights)
  !> \brief Check weighting in the Jensen–Shannon efficiency score.
  subroutine test_error_jdkgeweighted(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data
    real(dp), dimension(10) :: xc, yc
    real(dp), dimension(20) :: xd, yd1, yd2
    integer(i4) :: k

    if (.not. load_fixture(test, data)) return

    ! Default weights (sr=sgamma=sbeta=sjsd=1.0) must reduce exactly to JDKGE,
    ! so the reference values below intentionally match test_error_jdkge() above.
    call test%assert_close(JDKGEweighted(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 0.0709_sp, t_sp)
    call test%assert_close(JDKGEweighted(data%vec1, data%vec2, mask=data%maskvec), 0.0709_dp, t_dp)
    call test%assert_close(JDKGEweighted(real(data%vec1, sp), real(data%vec2, sp)), -0.1564_sp, t_sp)
    call test%assert_close(JDKGEweighted(data%vec1, data%vec2), -0.1564_dp, t_dp)

    ! Same degenerate inputs as test_error_jdkge(): with default weights this
    ! reduces exactly to JDKGE, so it must evaluate to the same well-defined
    ! 0.0 rather than crash or return NaN (see test_error_jdkge() for the full
    ! reasoning behind r=0/gamma=1/beta=1 in these zero-variance corner cases).
    xc = 5.0_dp
    yc = 5.0_dp
    call test%assert_close(JDKGEweighted(real(xc, sp), real(yc, sp)), 0.0_sp, t_sp)
    call test%assert_close(JDKGEweighted(xc, yc), 0.0_dp, t_dp)
    xc = 0.0_dp
    yc = 0.0_dp
    call test%assert_close(JDKGEweighted(real(xc, sp), real(yc, sp)), 0.0_sp, t_sp)
    call test%assert_close(JDKGEweighted(xc, yc), 0.0_dp, t_dp)

    ! Same shape-mismatched pair as test_error_jdkge(). sjsd=0 must switch the
    ! divergence term off entirely and reduce JDKGEweighted exactly to
    ! KGEprime - this is an exact mathematical identity, not an approximation.
    xd = (/ (real(10 + k, dp), k = 1, 20) /)
    yd1 = xd * 1.05_dp
    yd2 = (/ &
            13.9909_dp, 14.2382_dp, 14.5067_dp, 14.8016_dp, 15.1303_dp, &
            15.5039_dp, 15.9411_dp, 16.4773_dp, 17.1945_dp, 18.4104_dp, &
            24.6396_dp, 25.8555_dp, 26.5727_dp, 27.1089_dp, 27.5461_dp, &
            27.9197_dp, 28.2484_dp, 28.5433_dp, 28.8118_dp, 29.0591_dp /)

    call test%assert_close(JDKGEweighted(real(xd, sp), real(yd1, sp), sjsd=0.0_sp), KGEprime(real(xd, sp), real(yd1, sp)), t_sp)
    call test%assert_close(JDKGEweighted(xd, yd1, sjsd=0.0_dp), KGEprime(xd, yd1), t_dp)
    call test%assert_close(JDKGEweighted(real(xd, sp), real(yd2, sp), sjsd=0.0_sp), KGEprime(real(xd, sp), real(yd2, sp)), t_sp)
    call test%assert_close(JDKGEweighted(xd, yd2, sjsd=0.0_dp), KGEprime(xd, yd2), t_dp)

    ! Emphasizing the divergence term (sjsd=2.0) must move the score further
    ! below the default-weight JDKGE value, and by more for the pair with the
    ! larger distribution mismatch (yd2) than the aligned one (yd1).
    call test%assert_close(JDKGEweighted(real(xd, sp), real(yd1, sp), sjsd=2.0_sp), 0.6343_sp, t_sp)
    call test%assert_close(JDKGEweighted(xd, yd1, sjsd=2.0_dp), 0.6343_dp, t_dp)
    call test%assert_close(JDKGEweighted(real(xd, sp), real(yd2, sp), sjsd=2.0_sp), 0.2659_sp, t_sp)
    call test%assert_close(JDKGEweighted(xd, yd2, sjsd=2.0_dp), 0.2659_dp, t_dp)
    call test%assert_true(JDKGEweighted(xd, yd1, sjsd=2.0_dp) < JDKGE(xd, yd1))
    call test%assert_true(JDKGEweighted(xd, yd2, sjsd=2.0_dp) < JDKGE(xd, yd2))

  end subroutine test_error_jdkgeweighted

  ! Test MAE (order: sp-dp, 1D-2D-3D)
  !> \brief Check mean absolute error across kinds and ranks.
  subroutine test_error_mae(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(MAE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 1.6123_sp, t_sp)
    call test%assert_close(MAE(data%vec1, data%vec2, mask=data%maskvec), 1.6123_dp, t_dp)
    call test%assert_close(MAE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 2.1134_sp, t_sp)
    call test%assert_close(MAE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 2.1134_dp, t_dp)
    call test%assert_close(MAE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.9097_sp, t_sp)
    call test%assert_close(MAE(data%arr1, data%arr2, mask=data%mask), 0.9097_dp, t_dp)

    ! Without mask
    call test%assert_close(MAE(real(data%vec1, sp), real(data%vec2, sp)), 2.8149_sp, t_sp)
    call test%assert_close(MAE(data%vec1, data%vec2), 2.8149_dp, t_dp)
    call test%assert_close(MAE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 2.5415_sp, t_sp)
    call test%assert_close(MAE(data%arr1(:,:,1), data%arr2(:,:,4)), 2.5415_dp, t_dp)
    call test%assert_close(MAE(real(data%arr1, sp), real(data%arr2, sp)), 0.9000_sp, t_sp)
    call test%assert_close(MAE(data%arr1, data%arr2), 0.9000_dp, t_dp)

  end subroutine test_error_mae

  ! Test MSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check mean squared error across kinds and ranks.
  subroutine test_error_mse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(MSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 4.2183_sp, t_sp)
    call test%assert_close(MSE(data%vec1, data%vec2, mask=data%maskvec), 4.2183_dp, t_dp)
    call test%assert_close(MSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 5.6920_sp, t_sp)
    call test%assert_close(MSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 5.6920_dp, t_dp)
    call test%assert_close(MSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 1.0287_sp, t_sp)
    call test%assert_close(MSE(data%arr1, data%arr2, mask=data%mask), 1.0287_dp, t_dp)

    ! Without mask
    call test%assert_close(MSE(real(data%vec1, sp), real(data%vec2, sp)), 12.1489_sp, t_sp)
    call test%assert_close(MSE(data%vec1, data%vec2), 12.1489_dp, t_dp)
    call test%assert_close(MSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 8.1955_sp, t_sp)
    call test%assert_close(MSE(data%arr1(:,:,1), data%arr2(:,:,4)), 8.1955_dp, t_dp)
    call test%assert_close(MSE(real(data%arr1, sp), real(data%arr2, sp)), 1.0200_sp, t_sp)
    call test%assert_close(MSE(data%arr1, data%arr2), 1.0200_dp, t_dp)

  end subroutine test_error_mse

  ! Test NSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check Nash–Sutcliffe efficiency across kinds and ranks.
  subroutine test_error_nse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(NSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), -2.3368_sp, t_sp)
    call test%assert_close(NSE(data%vec1, data%vec2, mask=data%maskvec), -2.3368_dp, t_dp)
    call test%assert_close(NSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), -3.5026_sp, t_sp)
    call test%assert_close(NSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -3.5026_dp, t_dp)
    call test%assert_close(NSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.8164_sp, t_sp)
    call test%assert_close(NSE(data%arr1, data%arr2, mask=data%mask), 0.8164_dp, t_dp)

    ! Without mask
    call test%assert_close(NSE(real(data%vec1, sp), real(data%vec2, sp)), -0.6051_sp, t_sp)
    call test%assert_close(NSE(data%vec1, data%vec2), -0.6051_dp, t_dp)
    call test%assert_close(NSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.0828_sp, t_sp)
    call test%assert_close(NSE(data%arr1(:,:,1), data%arr2(:,:,4)), -0.0828_dp, t_dp)
    call test%assert_close(NSE(real(data%arr1, sp), real(data%arr2, sp)), 0.8905_sp, t_sp)
    call test%assert_close(NSE(data%arr1, data%arr2), 0.8905_dp, t_dp)

  end subroutine test_error_nse

  ! Test weighted NSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check weighted Nash–Sutcliffe efficiency.
  subroutine test_error_wnse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(wNSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), -1.8952_sp, t_sp)
    call test%assert_close(wNSE(data%vec1, data%vec2, mask=data%maskvec), -1.8952_dp, t_dp)
    call test%assert_close(wNSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), -2.0760_sp, t_sp)
    call test%assert_close(wNSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -2.0760_dp, t_dp)
    call test%assert_close(wNSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.7876_sp, t_sp)
    call test%assert_close(wNSE(data%arr1, data%arr2, mask=data%mask), 0.7876_dp, t_dp)

    ! Without mask
    call test%assert_close(wNSE(real(data%vec1, sp), real(data%vec2, sp)), -1.2210_sp, t_sp)
    call test%assert_close(wNSE(data%vec1, data%vec2), -1.2210_dp, t_dp)
    call test%assert_close(wNSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.3059_sp, t_sp)
    call test%assert_close(wNSE(data%arr1(:,:,1), data%arr2(:,:,4)), -0.3058_dp, t_dp)
    call test%assert_close(wNSE(real(data%arr1, sp), real(data%arr2, sp)), 0.8919_sp, t_sp)
    call test%assert_close(wNSE(data%arr1, data%arr2), 0.8919_dp, t_dp)

  end subroutine test_error_wnse

  ! Test SAE (order: sp-dp, 1D-2D-3D)
  !> \brief Check the sum of absolute errors across kinds and ranks.
  subroutine test_error_sae(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(SAE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 40.3063_sp, t_sp)
    call test%assert_close(SAE(data%vec1, data%vec2, mask=data%maskvec), 40.3063_dp, t_dp)
    call test%assert_close(SAE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 52.8359_sp, t_sp)
    call test%assert_close(SAE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 52.8359_dp, t_dp)
    call test%assert_close(SAE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 205.5999_sp, t_sp)
    call test%assert_close(SAE(data%arr1, data%arr2, mask=data%mask), 205.6000_dp, t_dp)

    ! Without mask
    call test%assert_close(SAE(real(data%vec1, sp), real(data%vec2, sp)), 152.0071_sp, t_sp)
    call test%assert_close(SAE(data%vec1, data%vec2), 152.0070_dp, t_dp)
    call test%assert_close(SAE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 137.2392_sp, t_sp)
    call test%assert_close(SAE(data%arr1(:,:,1), data%arr2(:,:,4)), 137.2392_dp, t_dp)
    call test%assert_close(SAE(real(data%arr1, sp), real(data%arr2, sp)), 388.7999_sp, t_sp)
    call test%assert_close(SAE(data%arr1, data%arr2), 388.8000_dp, t_dp)

  end subroutine test_error_sae

  ! Test SSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check the sum of squared errors across kinds and ranks.
  subroutine test_error_sse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(SSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 105.4575_sp, t_sp)
    call test%assert_close(SSE(data%vec1, data%vec2, mask=data%maskvec), 105.4575_dp, t_dp)
    call test%assert_close(SSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 142.3003_sp, t_sp)
    call test%assert_close(SSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 142.3003_dp, t_dp)
    call test%assert_close(SSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 232.4799_sp, t_sp)
    call test%assert_close(SSE(data%arr1, data%arr2, mask=data%mask), 232.4800_dp, t_dp)

    ! Without mask
    call test%assert_close(SSE(real(data%vec1, sp), real(data%vec2, sp)), 656.0394_sp, t_sp)
    call test%assert_close(SSE(data%vec1, data%vec2), 656.0395_dp, t_dp)
    call test%assert_close(SSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 442.5580_sp, t_sp)
    call test%assert_close(SSE(data%arr1(:,:,1), data%arr2(:,:,4)), 442.5579_dp, t_dp)
    call test%assert_close(SSE(real(data%arr1, sp), real(data%arr2, sp)), 440.6398_sp, t_sp)
    call test%assert_close(SSE(data%arr1, data%arr2), 440.6400_dp, t_dp)

  end subroutine test_error_sse

  ! Test RMSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check root mean squared error across kinds and ranks.
  subroutine test_error_rmse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(RMSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), 2.0538_sp, t_sp)
    call test%assert_close(RMSE(data%vec1, data%vec2, mask=data%maskvec), 2.0538_dp, t_dp)
    call test%assert_close(RMSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), 2.3858_sp, t_sp)
    call test%assert_close(RMSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), 2.3858_dp, t_dp)
    call test%assert_close(RMSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 1.0142_sp, t_sp)
    call test%assert_close(RMSE(data%arr1, data%arr2, mask=data%mask), 1.0142_dp, t_dp)

    ! Without mask
    call test%assert_close(RMSE(real(data%vec1, sp), real(data%vec2, sp)), 3.4855_sp, t_sp)
    call test%assert_close(RMSE(data%vec1, data%vec2), 3.4855_dp, t_dp)
    call test%assert_close(RMSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), 2.8628_sp, t_sp)
    call test%assert_close(RMSE(data%arr1(:,:,1), data%arr2(:,:,4)), 2.8628_dp, t_dp)
    call test%assert_close(RMSE(real(data%arr1, sp), real(data%arr2, sp)), 1.0100_sp, t_sp)
    call test%assert_close(RMSE(data%arr1, data%arr2), 1.0100_dp, t_dp)

  end subroutine test_error_rmse

  ! Test LNNSE (order: sp-dp, 1D-2D-3D)
  !> \brief Check log-transformed Nash–Sutcliffe efficiency.
  subroutine test_error_lnnse(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(LNNSE(real(data%vec1, sp), real(data%vec2, sp), mask=data%maskvec), -0.8993_sp, t_sp)
    call test%assert_close(LNNSE(data%vec1, data%vec2, mask=data%maskvec), -0.8993_dp, t_dp)
    call test%assert_close(LNNSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp), mask=data%mask(:,:,1)), -2.1656_sp, t_sp)
    call test%assert_close(LNNSE(data%arr1(:,:,1), data%arr2(:,:,4), mask=data%mask(:,:,1)), -2.1656_dp, t_dp)
    call test%assert_close(LNNSE(real(data%arr1, sp), real(data%arr2, sp), mask=data%mask), 0.8915_sp, t_sp)
    call test%assert_close(LNNSE(data%arr1, data%arr2, mask=data%mask), 0.8915_dp, t_dp)

    ! Without mask
    call test%assert_close(LNNSE(real(data%vec1, sp), real(data%vec2, sp)), -0.4641_sp, t_sp)
    call test%assert_close(LNNSE(data%vec1, data%vec2), -0.4641_dp, t_dp)
    call test%assert_close(LNNSE(real(data%arr1(:,:,1), sp), real(data%arr2(:,:,4), sp)), -0.0335_sp, t_sp)
    call test%assert_close(LNNSE(data%arr1(:,:,1), data%arr2(:,:,4)), -0.0335_dp, t_dp)
    call test%assert_close(LNNSE(real(data%arr1, sp), real(data%arr2, sp)), 0.9164_sp, t_sp)
    call test%assert_close(LNNSE(data%arr1, data%arr2), 0.9164_dp, t_dp)

  end subroutine test_error_lnnse

  ! Test SPAEF (order: dp, 1D)
  !> \brief Check spatial efficiency with and without a mask.
  subroutine test_error_spaef(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data

    if (.not. load_fixture(test, data)) return

    ! With mask
    call test%assert_close(SPAEF(data%vec1, data%vec2, mask=data%maskvec), 0.1653_dp, t_dp)

    ! Without mask
    call test%assert_close(SPAEF(data%vec1, data%vec2), -0.1105_dp, t_dp)

  end subroutine test_error_spaef

  ! Test CA (order: dp, 2D)
  !> \brief Check categorical agreement with and without a mask.
  subroutine test_error_ca(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(metric_fixture) :: data
    real(dp) :: res

    if (.not. load_fixture(test, data)) return

    res = CA(merge(1.0_dp, 0.0_dp, mod(int(data%arr1(:,:,1)), 2) == 1), &
      merge(1.0_dp, 0.0_dp, mod(int(data%arr1(:,:,4)), 2) == 1), mask = data%mask(:,:,1) )
    ! With mask
    ! converting values to 0 and 1 for classification accuracy use case
    call test%assert_close(res, 0.4800_dp, t_dp)

    res = CA(merge(1.0_dp, 0.0_dp, mod(int(data%arr1(:,:,1)), 2) == 1), merge(1.0_dp, 0.0_dp, mod(int(data%arr1(:,:,4)), 2) == 1))
    ! Without mask
    ! converting values to 0 and 1 for classification accuracy use case
    call test%assert_close(res, 0.4630_dp, t_dp)

  end subroutine test_error_ca

end program test_mo_errormeasures
