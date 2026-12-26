program test_mo_corr

  use mo_unittest, only: test_case, test_suite
  use mo_kind,   only: dp, sp, i4
  use mo_corr,   only: autocorr
  
  implicit none

  integer(i4), parameter :: n=1500
  logical, parameter :: mask(n) = .true.

  type(test_suite) :: suite
  call suite%run('coor_dp', test_coor_dp)
  call suite%run('coor_sp', test_coor_sp)
  call suite%finish()

contains

  !> \brief Check double-precision autocorrelation with and without a mask.
  subroutine test_coor_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: i
    real(dp), dimension(n)  ::  dat1, dat2
    real(dp), dimension(2)  ::  acfm_dp, acf_dp
    real(dp)                ::  t = 32.0_dp * epsilon(1.0_dp)

    forall(i=1:n) dat1(i) = real(i, dp)
    dat2 = dat1 + sin(dat1)

    call test%assert_close(autocorr(dat2, 0, mask), 1.0_dp, t, 'coor double precision')
    
    acfm_dp = autocorr(dat2, (/ 0, 5 /), mask)
    acf_dp = autocorr(dat2, (/ 0, 5 /))


    call test%assert_close(acfm_dp, acf_dp, t, 'coor double precision acf array')
    call test%assert_close(acf_dp(2), 0.99330793041485155_dp, t, 'coor double precision with lag')

  end subroutine test_coor_dp
  
  !> \brief Check single-precision autocorrelation with and without a mask.
  subroutine test_coor_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: i
    real(sp), dimension(n)  ::  sat1, sat2
    real(sp), dimension(2)  ::  acfm_sp, acf_sp
    real(sp)                ::  t = 32.0_sp * epsilon(1.0_sp)

    forall(i=1:n) sat1(i) = real(i, sp)
    sat2 = sat1 + sin(sat1)

    call test%assert_close(autocorr(sat2, 0, mask), 1.0_sp, t, 'coor single precision')

    acfm_sp = autocorr(sat2, (/ 0, 5 /), mask)
    acf_sp = autocorr(sat2, (/ 0, 5 /))

    call test%assert_close(acfm_sp, acf_sp, t, 'coor single precision acf array')
    call test%assert_close(acf_sp(2), 0.993306875_sp, t, 'coor single precision with lag')
  
  end subroutine test_coor_sp
  
end program test_mo_corr
