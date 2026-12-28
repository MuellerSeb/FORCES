program test_mo_histogram

  use mo_unittest, only: test_case, test_suite
  use mo_kind         , only: i4, dp
  use mo_histogram, only: histogram

  implicit none

  type(test_suite) :: suite
  call suite%run('histogram', test_histogram)
  call suite%finish()

contains

  !> \brief Check bin counts for the first input field.
  subroutine test_histogram(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(54) :: vec1
    real(dp), dimension(9,6,8) :: arr1
    integer(i4) :: i, j, k
    integer(i4), dimension(10) :: histogram_should

    write(*,*) ''
    write(*,*) 'Test mo_histogram.f90'
    open(unit=20, file='./files/field.dat', action='read', status='old')
    do k = 1, size(arr1, dim=3)
      do i = 1, size(arr1, dim=1)
        read(20,*) (arr1(i,j,k), j=1, size(arr1, dim=2))
      end do
    end do
    close(20)

    vec1 = reshape(arr1(:,:,1), [size(vec1)])
    histogram_should = (/ 3_i4, 8_i4,11_i4, 5_i4, 8_i4,11_i4, 8_i4, 0_i4, 0_i4, 0_i4 /)
    call test%assert_equal(histogram(vec1, num_bins = 10_i4, min_edge = 0.0_dp, max_edge = 15.0_dp), histogram_should)

  end subroutine test_histogram


end program test_mo_histogram
