module test_mo_spatialsimilarity_cases
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,              only: sp, dp
  use mo_spatialsimilarity, only: PD, NNDV
  use mo_message, only: error_message
  
  implicit none

  real(dp), dimension(3,3)  :: mat1, mat2 ! data arrays
  logical,  dimension(3,3)  :: masking    ! mask for excluding nodata values
  logical                   :: validity   ! number of valid cells

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call suite%run('spatialsim_dp', test_spatialsim_dp)
    call suite%run('spatialsim_sp', test_spatialsim_sp)
    call suite%run('spatialsim_masked', test_spatialsim_masked)
    call suite%finish()
  end subroutine run_tests

  ! Double precision
  !> \brief Check double-precision spatial similarity with and without a mask.
  subroutine test_spatialsim_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp)                 :: t

    mat1 = reshape((/12.0_dp,  4.0_dp, 15.0_dp, 17.0_dp, 10.0_dp,  2.0_dp,  1.0_dp, 11.0_dp, 20.0_dp/),(/3,3/))
    mat2 = reshape((/ 7.0_dp, 12.0_dp,  5.0_dp,  9.0_dp, 11.0_dp, 13.0_dp, 12.0_dp, 11.0_dp,  7.0_dp/),(/3,3/))  
  
    ! dp without mask
    t       = 1.e-5_dp
    masking = .true.
    call test%assert_close(NNDV(mat1(:,:), mat2(:,:), valid=validity), 0.29815_dp, t)
    call test%assert_true(validity)
    call test%assert_close(PD(mat1(:,:), mat2(:,:), mask=masking, valid=validity), 0.08148_dp, t)
    call test%assert_true(validity)

    ! dp with mask
    t       = 1.e-6_dp
    masking = reshape((/.TRUE., .TRUE., .FALSE., .FALSE., .TRUE., .TRUE., .TRUE., .TRUE., .FALSE./),(/3,3/))
    call test%assert_close(NNDV(mat1(:,:), mat2(:,:), mask=masking, valid=validity), 0.3_dp, t)
    call test%assert_true(validity)
    call test%assert_close(PD(mat1(:,:), mat2(:,:), mask=masking, valid=validity), 0.055556_dp, t)
    call test%assert_true(validity)

  end subroutine test_spatialsim_dp

  ! Single precision
  !> \brief Check single-precision spatial similarity with and without a mask.
  subroutine test_spatialsim_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(sp)                 :: t
  
    ! sp without mask
    t       = 1.e-5_sp
    masking = .true.
    call test%assert_close(NNDV(real(mat1(:,:), sp), real(mat2(:,:), sp)), 0.29815_sp, t)
    call test%assert_close(PD(real(mat1(:,:), sp), real(mat2(:,:), sp), mask=masking), 0.08148_sp, t)

    ! sp with mask
    t       = 1.e-6_sp
    masking = reshape((/.TRUE., .TRUE., .FALSE., .FALSE., .TRUE., .TRUE., .TRUE., .TRUE., .FALSE./),(/3,3/))
    call test%assert_close(NNDV(real(mat1(:,:), sp), real(mat2(:,:), sp), mask=masking), 0.3_sp, t)
    call test%assert_close(PD(real(mat1(:,:), sp), real(mat2(:,:), sp), mask=masking), 0.055556_sp, t)

  end subroutine test_spatialsim_sp

  ! Entire mask false
  !> \brief Check spatial similarity when every cell is masked.
  subroutine test_spatialsim_masked(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    masking = .false.
    call test%assert_equal(NNDV(mat1(:,:), mat2(:,:), valid=validity, mask=masking), 0._dp)
    call test%assert_false(validity)
    call test%assert_equal(PD(mat1(:,:), mat2(:,:), valid=validity, mask=masking), 0._dp)
    call test%assert_false(validity)

  end subroutine test_spatialsim_masked
  
end module test_mo_spatialsimilarity_cases

program test_mo_spatialsimilarity
  use test_mo_spatialsimilarity_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_spatialsimilarity
