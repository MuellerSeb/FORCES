program test_mo_orderpack
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,      only: i4, dp, sp
  use mo_orderpack, only: refsor, mrgrnk, indmed, omedian, sort, sort_index
  
  implicit none

  integer(i4), dimension(10) :: ii
  
  type(test_suite) :: suite
  call suite%run('orderpack_dp', test_orderpack_dp)
  call suite%run('orderpack_sp', test_orderpack_sp)
  call suite%run('orderpack_indmed_i4', test_orderpack_indmed_i4)
  call suite%finish()

contains
  
  ! Double precision
  !> \brief Check double-precision sorting, ranking, and medians.
  subroutine test_orderpack_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp),    dimension(10) :: dat1, dat2
    real(dp),    dimension(5) :: dat3
    integer(i4) :: idx

    ! sort
    dat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    dat2 = dat1(10:1:-1)
    call refsor(dat2)
    call test%assert_equal(dat2, dat1)
    dat2 = dat1(10:1:-1)
    call mrgrnk(dat2, ii)
    ! Materialize indexed sections for compilers that require contiguous assertion inputs.
    call test%assert_equal([dat2(ii)], dat1)
    ! sort aliases
    dat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    dat2 = dat1(10:1:-1)
    call sort(dat2)
    call test%assert_equal(dat2, dat1)
    dat2 = dat1(10:1:-1)
    ii = sort_index(dat2)
    call test%assert_equal([dat2(ii)], dat1)
 
    ! median
    call test%assert_equal(omedian(dat1), 5.5_dp)
    dat3 = [11.0_dp,  1.0_dp,  7.0_dp,  3.0_dp,  5.0_dp]
    call indmed(dat3, idx)
    call test%assert_equal(idx, 5_i4)

  end subroutine test_orderpack_dp

  ! Single precision
  !> \brief Check single-precision sorting, ranking, and medians.
  subroutine test_orderpack_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(sp),    dimension(10) :: sat1, sat2
    real(sp),    dimension(5) :: sat3
    integer(i4) :: idx
  
    ! sort
    sat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    sat2 = sat1(10:1:-1)
    call refsor(sat2)
    call test%assert_equal(sat2, sat1)
    sat2 = sat1(10:1:-1)
    call mrgrnk(sat2, ii)
    call test%assert_equal([sat2(ii)], sat1)
    ! sort aliases
    sat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    sat2 = sat1(10:1:-1)
    call sort(sat2)
    call test%assert_equal(sat2, sat1)
    sat2 = sat1(10:1:-1)
    ii = sort_index(sat2)
    call test%assert_equal([sat2(ii)], sat1)

    ! median
    call test%assert_equal(omedian(sat1), 5.5_sp)
    sat3 = [11.0_sp,  1.0_sp,  7.0_sp,  3.0_sp,  5.0_sp]
    call indmed(sat3, idx)
    call test%assert_equal(idx, 5_i4)

  end subroutine test_orderpack_sp

  !> \brief Check the integer median index.
  subroutine test_orderpack_indmed_i4(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4), dimension(5) :: idat
    integer(i4) :: idx

    idat = [11_i4, 1_i4, 7_i4, 3_i4, 5_i4]
    call indmed(idat, idx)
    call test%assert_equal(idx, 5_i4)

  end subroutine test_orderpack_indmed_i4

end program test_mo_orderpack
