program test_mo_percentile
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,        only: dp, sp, i4
  use mo_percentile,  only: median, percentile, qmedian, n_element
  use mo_orderpack,   only: sort
  USE mo_utils,       only: eq, ne, le, ge

  implicit none

  type(test_suite) :: suite
  call suite%run('percentile_dp', test_percentile_dp)
  call suite%run('percentile_sp', test_percentile_sp)
  call suite%finish()

contains

  ! Double precision
  !> \brief Check double-precision medians and percentile modes.
  subroutine test_percentile_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp), dimension(10) :: dat
    real(dp), dimension(2)  :: dqua
    real(dp)                :: t

    t = 32.0_dp * epsilon(1.0_dp)
  
    dat = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    
    ! Median dp
    call test%assert_close(median(dat), 5.5_dp, t, 'median dp even n')
    call test%assert_close(median(dat(:9)), 5._dp, t, 'median dp odd n')
    call test%assert_close(median(dat,mask=ne(dat,10._dp)), 5._dp, t, 'median dp masked odd n')
    call test%assert_close(median(dat,mask=le(dat,8._dp)), 4.5_dp, t, 'median dp masked even n')
    call test%assert_close(qmedian(dat), 5.5_dp, t, 'quick median dp even n')
    call test%assert_close(qmedian(dat(:9)), 5._dp, t, 'quick median dp odd n')

    ! N Elements dp
    call test%assert_close(n_element(dat,4), 4._dp, t, 'nth smallest element dp')
    call test%assert_close(n_element(dat,1, mask= ge(dat,2._dp)), 2._dp, t, 'nth smallest element dp masked')

    ! Percentile 0d dp
    call test%assert_close(percentile(dat, 95._dp), 10._dp, t, 'percentile 0d dp default')
    call test%assert_close(percentile(dat, 75._dp, mode_in=1_i4), 8._dp, t, 'percentile 0d dp mode 1')
    call test%assert_close(percentile(dat, 75._dp, mode_in=2_i4), 7.5_dp, t, 'percentile 0d dp mode 2')
    call test%assert_close(percentile(dat, 75._dp, mode_in=3_i4), 8._dp, t, 'percentile 0d dp mode 3')
    call test%assert_close(percentile(dat, 75._dp, mode_in=4_i4), 8._dp, t, 'percentile 0d dp mode 4')
    call test%assert_close(percentile(dat, 75._dp, mode_in=5_i4), 8.25_dp, t, 'percentile 0d dp mode 5')
    call test%assert_close(percentile(dat, 75._dp, mode_in=6_i4), 7.75_dp, t, 'percentile 0d dp mode 6')
    call test%assert_equal(nint(percentile(dat, 75._dp, mode_in=7_i4)*10000._dp), 80833_i4, 'percentile 0d dp mode 7')
    call test%assert_close(percentile(dat, 75._dp, mode_in=8_i4), 8.0625_dp, t, 'percentile 0d dp mode 8')
    call test%assert_close(percentile(dat, 75._dp, mask= ne(dat, 10._dp)), 7._dp, t, 'percentile 0d dp masked')

    ! Percentile 1d dp
    dqua = percentile(dat,(/50._dp, 95._dp/))
    call test%assert_close(dqua(1), 5._dp, t, 'percentile 1d dp default')
    call test%assert_close(dqua(2), 10._dp, t, 'percentile 1d dp default')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=1_i4)
    call test%assert_close(dqua(1), 5._dp, t, 'percentile 1d dp mode 1')
    call test%assert_close(dqua(2), 8._dp, t, 'percentile 1d dp mode 1')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=2_i4)
    call test%assert_close(dqua(1), 5._dp, t, 'percentile 1d dp mode 2')
    call test%assert_close(dqua(2), 7.5_dp, t, 'percentile 1d dp mode 2')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=3_i4)
    call test%assert_close(dqua(1), 5._dp, t, 'percentile 1d dp mode 3')
    call test%assert_close(dqua(2), 8._dp, t, 'percentile 1d dp mode 3')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=4_i4)
    call test%assert_close(dqua(1), 5.5_dp, t, 'percentile 1d dp mode 4')
    call test%assert_close(dqua(2), 8._dp, t, 'percentile 1d dp mode 4')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=5_i4)
    call test%assert_close(dqua(1), 5.5_dp, t, 'percentile 1d dp mode 5')
    call test%assert_close(dqua(2), 8.25_dp, t, 'percentile 1d dp mode 5')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=6_i4)
    call test%assert_close(dqua(1), 5.5_dp, t, 'percentile 1d dp mode 6')
    call test%assert_close(dqua(2), 7.75_dp, t, 'percentile 1d dp mode 6')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=7_i4)
    call test%assert_close(dqua(1), 5.5_dp, t, 'percentile 1d dp mode 7')
    call test%assert_equal(nint(dqua(2)*10000._dp), 80833_i4, 'percentile 1d dp mode 7')
    dqua = percentile(dat,(/50._dp,75._dp/), mode_in=8_i4)
    call test%assert_close(dqua(1), 5.5_dp, t, 'percentile 1d dp mode 8')
    call test%assert_close(dqua(2), 8.0625_dp, t, 'percentile 1d dp mode 8')

  end subroutine test_percentile_dp

  ! Single precision
  !> \brief Check single-precision medians and percentile modes.
  subroutine test_percentile_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(sp), dimension(10) :: sat
    real(sp), dimension(2)  :: squa
    real(sp)                :: t

    t = 32.0_sp * epsilon(1.0_sp)
  
    sat = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    
    ! Median sp
    call test%assert_close(median(sat), 5.5_sp, t, 'median sp even n')
    call test%assert_close(median(sat(:9)), 5._sp, t, 'median sp odd n')
    call test%assert_close(median(sat,mask=ne(sat,10._sp)), 5._sp, t, 'median sp masked odd n')
    call test%assert_close(median(sat,mask=le(sat,8._sp)), 4.5_sp, t, 'median sp masked even n')
    call test%assert_close(qmedian(sat), 5.5_sp, t, 'quick median sp even n')
    call test%assert_close(qmedian(sat(:9)), 5._sp, t, 'quick median sp odd n')

    ! N Elements sp
    call test%assert_close(n_element(sat,4), 4._sp, t, 'nth smallest element sp')
    call test%assert_close(n_element(sat,1, mask= ge(sat,2._sp)), 2._sp, t, 'nth smallest element sp masked')

    ! Percentile 0d sp
    call test%assert_close(percentile(sat, 95._sp), 10._sp, t, 'percentile 0d sp default')
    call test%assert_close(percentile(sat, 75._sp, mode_in=1_i4), 8._sp, t, 'percentile 0d sp mode 1')
    call test%assert_close(percentile(sat, 75._sp, mode_in=2_i4), 7.5_sp, t, 'percentile 0d sp mode 2')
    call test%assert_close(percentile(sat, 75._sp, mode_in=3_i4), 8._sp, t, 'percentile 0d sp mode 3')
    call test%assert_close(percentile(sat, 75._sp, mode_in=4_i4), 8._sp, t, 'percentile 0d sp mode 4')
    call test%assert_close(percentile(sat, 75._sp, mode_in=5_i4), 8.25_sp, t, 'percentile 0d sp mode 5')
    call test%assert_close(percentile(sat, 75._sp, mode_in=6_i4), 7.75_sp, t, 'percentile 0d sp mode 6')
    call test%assert_equal(nint(percentile(sat, 75._sp, mode_in=7_i4)*10000._sp), 80833_i4, 'percentile 0d sp mode 7')
    call test%assert_close(percentile(sat, 75._sp, mode_in=8_i4), 8.0625_sp, t, 'percentile 0d sp mode 8')
    call test%assert_close(percentile(sat, 75._sp, mask= ne(sat, 10._sp)), 7._sp, t, 'percentile 0d sp masked')

    ! Percentile 1d sp
    squa = percentile(sat,(/50._sp, 95._sp/))
    call test%assert_close(squa(1), 5._sp, t, 'percentile 1d sp default')
    call test%assert_close(squa(2), 10._sp, t, 'percentile 1d sp default')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=1_i4)
    call test%assert_close(squa(1), 5._sp, t, 'percentile 1d sp mode 1')
    call test%assert_close(squa(2), 8._sp, t, 'percentile 1d sp mode 1')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=2_i4)
    call test%assert_close(squa(1), 5._sp, t, 'percentile 1d sp mode 2')
    call test%assert_close(squa(2), 7.5_sp, t, 'percentile 1d sp mode 2')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=3_i4)
    call test%assert_close(squa(1), 5._sp, t, 'percentile 1d sp mode 3')
    call test%assert_close(squa(2), 8._sp, t, 'percentile 1d sp mode 3')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=4_i4)
    call test%assert_close(squa(1), 5.5_sp, t, 'percentile 1d sp mode 4')
    call test%assert_close(squa(2), 8._sp, t, 'percentile 1d sp mode 4')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=5_i4)
    call test%assert_close(squa(1), 5.5_sp, t, 'percentile 1d sp mode 5')
    call test%assert_close(squa(2), 8.25_sp, t, 'percentile 1d sp mode 5')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=6_i4)
    call test%assert_close(squa(1), 5.5_sp, t, 'percentile 1d sp mode 6')
    call test%assert_close(squa(2), 7.75_sp, t, 'percentile 1d sp mode 6')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=7_i4)
    call test%assert_close(squa(1), 5.5_sp, t, 'percentile 1d sp mode 7')
    call test%assert_equal(nint(squa(2)*10000._sp), 80833_i4, 'percentile 1d sp mode 7')
    squa = percentile(sat,(/50._sp,75._sp/), mode_in=8_i4)
    call test%assert_close(squa(1), 5.5_sp, t, 'percentile 1d sp mode 8')
    call test%assert_close(squa(2), 8.0625_sp, t, 'percentile 1d sp mode 8')

  end subroutine test_percentile_sp

  ! Test speed
  ! @test
  ! subroutine test_percentile_speed()
  
  !   integer,  parameter :: nele = 10000000
  !   real(dp), dimension(nele) :: big, buf
  !   real(dp) :: med
  !   integer  :: i, istart, istop

  !   do i = 1, nele
  !     call random_number(big(i))
  !   end do
  !   ! forall(i=1:nele) big(i) = real(i,dp)
  !   ! forall(i=1:nele/2) big(2*i) = real(i,dp)
  
  !   buf = big
  !   call system_clock(istart)
  !   med =  median(buf)
  !   call system_clock(istop)
  !   write(*,*) "median: ", med, istop - istart
  
  !   buf = big
  !   call system_clock(istart)
  !   med =  n_element(buf,nele/2+1)
  !   call system_clock(istop)
  !   write(*,*) "n_element: ", med, istop - istart
  
  !   buf = big
  !   call system_clock(istart)
  !   med =  median(buf)
  !   call system_clock(istop)
  !   write(*,*) "median: ", med, istop - istart
  
  !   buf = big
  !   call system_clock(istart)
  !   med = qmedian(buf)
  !   call system_clock(istop)
  !   write(*,*) "qmedian: ", med, istop - istart
  
  !   buf = big
  !   call system_clock(istart)
  !   call sort(buf)
  !   med = buf(nele/2+1)
  !   call system_clock(istop)
  !   write(*,*) "sort: ", med, istop - istart

  ! end subroutine test_percentile_speed
  
end program test_mo_percentile
