module test_mo_histogram_cases

  use mo_unittest, only: test_case, test_suite
  use mo_kind         , only: i4, dp
  use mo_message, only: error_message
  use mo_histogram, only: histogram

  implicit none

  real(dp)                    :: t_dp
  real(dp), dimension(54)     :: vec1
  real(dp), dimension(9,6,8)  :: arr1

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call errormeasures_initial()
    call suite%run('histogram', test_histogram)
    call suite%finish()
  end subroutine run_tests

  !> \brief Read the input field and prepare the sample.
  subroutine errormeasures_initial()

    integer(i4)                 :: i, j, k
    integer(i4), dimension(10)  :: histogram_should

    write(*,*) ''
    write(*,*) 'Test mo_histogram.f90'
    ! read random number array - shape = (6,9,5)
    open(unit=20, file='./files/field.dat', action='read', status='old')
    do k = 1, size(arr1, dim=3)
      do i = 1, size(arr1, dim=1)
          read(20,*) (arr1(i,j,k), j=1, size(arr1, dim=2))
      end do
    end do
    close(20)
    !
    ! create example for 1D
    vec1     = reshape(arr1(:,:,1), (/size(arr1, dim=1)*size(arr1, dim=2)/))
    t_dp     = 1.e-4_dp

  end subroutine errormeasures_initial

  ! Test Bias (order: sp-dp, 1D-2D-3D)
  !> \brief Check bin counts for the first input field.
  subroutine test_histogram(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), dimension(10) :: histogram_should
    ! With mask

    ! Without mask
    histogram_should = (/ 3_i4, 8_i4,11_i4, 5_i4, 8_i4,11_i4, 8_i4, 0_i4, 0_i4, 0_i4 /)
    call test%assert_equal(histogram(vec1, num_bins = 10_i4, min_edge = 0.0_dp, max_edge = 15.0_dp), histogram_should)

  end subroutine test_histogram


end module test_mo_histogram_cases

program test_mo_histogram
  use test_mo_histogram_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_histogram
