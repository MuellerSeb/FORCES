program test_mo_eckhardt_filter
  use mo_unittest, only: test_case, test_suite
  use mo_eckhardt_filter, only: eckhardt_filter, fit_alpha, BFI
  use mo_io, only: loadtxt
  use mo_kind, only : dp

  implicit none

  type(test_suite) :: suite
  call suite%run('fit', test_fit)
  call suite%run('fit with mask', test_fit_mask)
  call suite%finish()

contains

  !> \brief Check the filter fit.
  subroutine test_fit(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable :: dat(:,:), baseflow(:)
    real(dp) :: alpha_out, BFI_out

    call loadtxt("./files/discharge.txt", dat, skiprows=2)

    alpha_out = fit_alpha(dat(:,1))
    baseflow = eckhardt_filter(alpha_out, dat(:,1))
    BFI_out = BFI(baseflow, dat(:,1))

    call test%assert_close(alpha_out, 0.99718_dp, real(0.0001, dp), 'Check alpha')
    call test%assert_close(BFI_out, 0.40635_dp, real(0.0001, dp), 'Check BFI')

  end subroutine test_fit

  !> \brief Check the fit with the ten-year mask.
  subroutine test_fit_mask(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable :: dat(:,:), baseflow(:)
    logical, allocatable :: mask(:)
    real(dp) :: alpha_out, BFI_out

    call loadtxt("./files/discharge.txt", dat, skiprows=2)
    allocate(mask(size(dat(:,1))))
    mask(:) = .false.
    ! only first 10 years
    mask(1 : 365*10) = .true.
    alpha_out = fit_alpha(dat(:,1), mask=mask)
    baseflow = eckhardt_filter(alpha_out, dat(:,1), mask=mask)
    BFI_out = BFI(baseflow, dat(:,1), mask=mask)

    call test%assert_close(alpha_out, 0.99634_dp, real(0.0001, dp), 'Check alpha')
    call test%assert_close(BFI_out, 0.43507_dp, real(0.0001, dp), 'Check BFI')

  end subroutine test_fit_mask

end program test_mo_eckhardt_filter
