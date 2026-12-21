program test_mo_moment
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,   only: dp, sp
  use mo_moment, only: absdev, average, central_moment, central_moment_var, correlation, &
       covariance, kurtosis, mean, mixed_central_moment, mixed_central_moment_var, &
       moment, skewness, stddev, variance
  use mo_utils, only: ne
  use mo_message, only: error_message
  
  implicit none
  
  type(test_suite) :: suite
  call suite%run('moment_dp', test_moment_dp)
  call suite%run('moment_sp', test_moment_sp)
  call suite%finish()

contains

  ! test moment double precision
  !> \brief Check double-precision moments, masks, and paired samples.
  subroutine test_moment_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
     
    real(dp), dimension(10) :: dat1, dat2
    real(dp) :: a_dp, v_dp, s_dp, k_dp, m_dp, std_dp, ad_dp
    real(dp) :: t = 1.e-1_dp

    Write(*,*) ''
    Write(*,*) 'Test mo_moment.f90'

    dat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)

    ! Test standard
    call test%assert_close(mean(dat1), 5.5_dp, t, 'mean')
    call test%assert_close(average(dat1), 5.5_dp, t, 'average')
    call test%assert_close(variance(dat1), 9.2_dp, t, 'variance')
    call test%assert_close(stddev(dat1), 3.0_dp, t, 'stddev')
    call test%assert_close(skewness(dat1), 0.0_dp, t, 'skewness')
    call test%assert_close(kurtosis(dat1), -1.6_dp, t, 'kurtosis')
    call test%assert_close(absdev(dat1), 2.5_dp, t, 'absdev')
    call test%assert_close(central_moment(dat1,2), 8.25_dp, t*1.e-1_dp, 'central_moment')
    call test%assert_close(central_moment_var(dat1,2), 5.3_dp, t, 'central_moment_var')
    ! Test the mask
    call test%assert_close(mean(dat1(1:9)), 5.0_dp, t, 'mean on sliced input')
    call test%assert_close(average(dat1(1:9)), 5.0_dp, t, 'average on sliced input')
    call test%assert_close(variance(dat1(1:9)), 7.5_dp, t, 'variance on sliced input')
    call test%assert_close(stddev(dat1(1:9)), 2.7_dp, t, 'stddev on sliced input')
    call test%assert_close(skewness(dat1(1:9)), 0.0_dp, t, 'skewness on sliced input')
    call test%assert_close(kurtosis(dat1(1:9)), -1.6_dp, t, 'kurtosis on sliced input')
    call test%assert_close(absdev(dat1(1:9)), 2.2_dp, t, 'absdev on sliced input')
    call test%assert_close(central_moment(dat1(1:9),2), 6.7_dp, t, 'central_moment on sliced input')
    call test%assert_close(central_moment_var(dat1(1:9),2), 3.8_dp, t, 'central_moment_var on sliced input')
    call test%assert_close(mean(dat1, mask=ne(dat1,10._dp)), 5.0_dp, t, 'mean with mask')
    call test%assert_close(average(dat1, mask=ne(dat1,10._dp)), 5.0_dp, t, 'average with mask')
    call test%assert_close(variance(dat1, mask=ne(dat1,10._dp)), 7.5_dp, t, 'variance with mask')
    call test%assert_close(stddev(dat1, mask=ne(dat1,10._dp)), 2.7_dp, t, 'stddev with mask')
    call test%assert_close(skewness(dat1, mask=ne(dat1,10._dp)), 0.0_dp, t, 'skewness with mask')
    call test%assert_close(kurtosis(dat1, mask=ne(dat1,10._dp)), -1.6_dp, t, 'kurtosis with mask')
    call test%assert_close(absdev(dat1, mask=ne(dat1,10._dp)), 2.2_dp, t, 'absdev with mask')
    call test%assert_close(central_moment(dat1, 2, mask=ne(dat1,10._dp)), 6.7_dp, t, 'central_moment with mask')
    call test%assert_close(central_moment_var(dat1, 2, mask=ne(dat1,10._dp)), 3.8_dp, t, 'central_moment_var with mask')
    ! Test moment
    call moment(dat1, average=a_dp, variance=v_dp, skewness=s_dp, kurtosis=k_dp, mean=m_dp, &
         stddev=std_dp, absdev=ad_dp, mask=ne(dat1,10._dp))
    call test%assert_close(m_dp, 5.0_dp, t, 'mean from moment')
    call test%assert_close(a_dp, 5.0_dp, t, 'average from moment')
    call test%assert_close(v_dp, 7.5_dp, t, 'variance from moment')
    call test%assert_close(std_dp, 2.7_dp, t, 'standard deviation from moment')
    call test%assert_close(s_dp, 0.0_dp, t, 'skewness from moment')
    call test%assert_close(k_dp, -1.6_dp, t, 'kurtosis from moment')
    call test%assert_close(ad_dp, 2.2_dp, t, 'absolute deviation from moment')
    ! Test the double input functions
    dat2 = (/ 1.3, 2.7, 3.9, 5.5, 7., 8.8, 11., 13., 15., 16. /)
    call test%assert_close(correlation(dat1,dat2), 0.9_dp, t, 'correlation')
    call test%assert_close(covariance(dat1,dat2), 14.1_dp, t, 'covariance')
    call test%assert_close(mixed_central_moment(dat1,dat2,1,1), 14.1_dp, t, 'mixed_central_moment')
    call test%assert_close(mixed_central_moment_var(dat1,dat2,1,1), 14.2_dp, t, 'mixed_central_moment_var')
    call test%assert_close(correlation(dat1(1:9),dat2(1:9)), 0.9_dp, t, 'correlation on sliced input')
    call test%assert_close(covariance(dat1(1:9),dat2(1:9)), 11.5_dp, t, 'covariance on sliced input')
    call test%assert_close(mixed_central_moment(dat1(1:9),dat2(1:9),1,1), 11.5_dp, t, 'mixed_central_moment on sliced input')
    call test%assert_close(mixed_central_moment_var(dat1(1:9),dat2(1:9),1,1), &
      11.3_dp, t, 'mixed_central_moment_var on sliced input')
    call test%assert_close(correlation(dat1,dat2, mask=(ne(dat1,10._dp).and.ne(dat2,10._dp))), 0.9_dp, t, 'correlation with mask')
    call test%assert_close(covariance(dat1,dat2, mask=(ne(dat1,10._dp).and.ne(dat2,10._dp))), 11.5_dp, t, 'covariance with mask')
    call test%assert_close(mixed_central_moment(dat1,dat2,1,1, mask=(ne(dat1,10._dp).and.ne(dat2,10._dp))), &
      11.5_dp, t, 'mixed_central_moment with mask')
    call test%assert_close(mixed_central_moment_var(dat1,dat2,1,1, mask=(ne(dat1,10._dp).and.ne(dat2,10._dp))), &
      11.3_dp, t, 'mixed_central_moment_var with mask')

  end subroutine test_moment_dp

  ! test moment single precision
  !> \brief Check single-precision moments, masks, and paired samples.
  subroutine test_moment_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(sp), dimension(10) :: sat1, sat2
    real(sp) :: a_sp, v_sp, s_sp, k_sp, m_sp, std_sp, ad_sp
    real(sp) :: t = 1.e-1_sp

    sat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)

    ! Test standard
    call test%assert_close(mean(sat1), 5.5_sp, t, 'mean')
    call test%assert_close(average(sat1), 5.5_sp, t, 'average')
    call test%assert_close(variance(sat1), 9.2_sp, t, 'variance')
    call test%assert_close(stddev(sat1), 3._sp, t, 'stddev')
    call test%assert_close(skewness(sat1), 0._sp, t, 'skewness')
    call test%assert_close(kurtosis(sat1), -1.6_sp, t, 'kurtosis')
    call test%assert_close(absdev(sat1), 2.5_sp, t, 'absdev')
    call test%assert_close(central_moment(sat1,2), 8.25_sp, t*1.e-1_sp, 'central_moment')
    call test%assert_close(central_moment_var(sat1,2), 5.3_sp, t, 'central_moment_var')
    ! Test the mask
    call test%assert_close(mean(sat1(1:9)), 5._sp, t, 'mean on sliced input')
    call test%assert_close(average(sat1(1:9)), 5._sp, t, 'average on sliced input')
    call test%assert_close(variance(sat1(1:9)), 7.5_sp, t, 'variance on sliced input')
    call test%assert_close(stddev(sat1(1:9)), 2.7_sp, t, 'stddev on sliced input')
    call test%assert_close(skewness(sat1(1:9)), 0._sp, t, 'skewness on sliced input')
    call test%assert_close(kurtosis(sat1(1:9)), -1.6_sp, t, 'kurtosis on sliced input')
    call test%assert_close(absdev(sat1(1:9)), 2.2_sp, t, 'absdev on sliced input')
    call test%assert_close(central_moment(sat1(1:9),2), 6.7_sp, t, 'central_moment on sliced input')
    call test%assert_close(central_moment_var(sat1(1:9),2), 3.8_sp, t, 'central_moment_var on sliced input')
    call test%assert_close(mean(sat1, mask=ne(sat1,10._sp)), 5._sp, t, 'mean with mask')
    call test%assert_close(average(sat1, mask=ne(sat1,10._sp)), 5._sp, t, 'average with mask')
    call test%assert_close(variance(sat1, mask=ne(sat1,10._sp)), 7.5_sp, t, 'variance with mask')
    call test%assert_close(stddev(sat1, mask=ne(sat1,10._sp)), 2.7_sp, t, 'stddev with mask')
    call test%assert_close(skewness(sat1, mask=ne(sat1,10._sp)), 0._sp, t, 'skewness with mask')
    call test%assert_close(kurtosis(sat1, mask=ne(sat1,10._sp)), -1.6_sp, t, 'kurtosis with mask')
    call test%assert_close(absdev(sat1, mask=ne(sat1,10._sp)), 2.2_sp, t, 'absdev with mask')
    call test%assert_close(central_moment(sat1, 2, mask=ne(sat1,10._sp)), 6.7_sp, t, 'central_moment with mask')
    call test%assert_close(central_moment_var(sat1, 2, mask=ne(sat1,10._sp)), 3.8_sp, t, 'central_moment_var with mask')
    ! Test moment
    call moment(sat1, average=a_sp, variance=v_sp, skewness=s_sp, kurtosis=k_sp, mean=m_sp, &
        stddev=std_sp, absdev=ad_sp, mask=ne(sat1,10._sp))
    call test%assert_close(m_sp, 5._sp, t, 'mean from moment')
    call test%assert_close(a_sp, 5._sp, t, 'average from moment')
    call test%assert_close(v_sp, 7.5_sp, t, 'variance from moment')
    call test%assert_close(std_sp, 2.7_sp, t, 'standard deviation from moment')
    call test%assert_close(s_sp, 0._sp, t, 'skewness from moment')
    call test%assert_close(k_sp, -1.6_sp, t, 'kurtosis from moment')
    call test%assert_close(ad_sp, 2.2_sp, t, 'absolute deviation from moment')
    ! Test the double input functions
    sat2 = (/ 1.3, 2.7, 3.9, 5.5, 7., 8.8, 11., 13., 15., 16. /)
    call test%assert_close(correlation(sat1,sat2), 0.9_sp, t, 'correlation')
    call test%assert_close(covariance(sat1,sat2), 14.1_sp, t, 'covariance')
    call test%assert_close(mixed_central_moment(sat1,sat2,1,1), 14.1_sp, t, 'mixed_central_moment')
    call test%assert_close(mixed_central_moment_var(sat1,sat2,1,1), 14.2_sp, t, 'mixed_central_moment_var')
    call test%assert_close(correlation(sat1(1:9),sat2(1:9)), 0.9_sp, t, 'correlation on sliced input')
    call test%assert_close(covariance(sat1(1:9),sat2(1:9)), 11.5_sp, t, 'covariance on sliced input')
    call test%assert_close(mixed_central_moment(sat1(1:9),sat2(1:9),1,1), 11.5_sp, t, 'mixed_central_moment on sliced input')
    call test%assert_close(mixed_central_moment_var(sat1(1:9),sat2(1:9),1,1), &
      11.3_sp, t, 'mixed_central_moment_var on sliced input')
    call test%assert_close(correlation(sat1,sat2, mask=(ne(sat1,10._sp).and.ne(sat2,10._sp))), 0.9_sp, t, 'correlation with mask')
    call test%assert_close(covariance(sat1,sat2, mask=(ne(sat1,10._sp).and.ne(sat2,10._sp))), 11.5_sp, t, 'covariance with mask')
    call test%assert_close(mixed_central_moment(sat1,sat2,1,1, mask=(ne(sat1,10._sp).and.ne(sat2,10._sp))), &
      11.5_sp, t, 'mixed_central_moment with mask')
    call test%assert_close(mixed_central_moment_var(sat1,sat2,1,1, mask=(ne(sat1,10._sp).and.ne(sat2,10._sp))), &
      11.3_sp, t, 'mixed_central_moment_var with mask')

  end subroutine test_moment_sp
  
end program test_mo_moment
