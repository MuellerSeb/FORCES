program test_mo_orderpack_parallel

  use mo_unittest, only: test_case, test_suite
  use mo_kind,      only: i4, dp
  use mo_orderpack, only: indmed

  implicit none

  type(test_suite) :: suite
  call suite%run('orderpack_indmed_parallel', test_orderpack_indmed_parallel)
  call suite%finish()

contains

  !> \brief Find median indices concurrently.
  subroutine test_orderpack_indmed_parallel(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4), parameter :: ncases = 128_i4
    real(dp) :: dat(5, ncases)
    integer(i4) :: idx(ncases)
    integer(i4) :: i

    do i = 1_i4, ncases
      dat(:, i) = [5.0_dp + 10.0_dp * real(i - 1_i4, dp), &
                   1.0_dp + 10.0_dp * real(i - 1_i4, dp), &
                   3.0_dp + 10.0_dp * real(i - 1_i4, dp), &
                   2.0_dp + 10.0_dp * real(i - 1_i4, dp), &
                   4.0_dp + 10.0_dp * real(i - 1_i4, dp)]
      idx(i) = 0_i4
    end do

    !$omp parallel do default(shared) private(i) schedule(static)
    do i = 1_i4, ncases
      call indmed(dat(:, i), idx(i))
    end do
    !$omp end parallel do

    call test%assert_equal(idx, 3_i4, 'Median index for each input column')

  end subroutine test_orderpack_indmed_parallel

end program test_mo_orderpack_parallel
