program test_mo_orderpack
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,      only: i4, dp, sp
  use mo_orderpack, only: refsor, mrgrnk, indmed, omedian, sort, sort_index, inssor
  
  implicit none

  integer(i4), parameter :: descending_indices(10) = [10_i4, 9_i4, 8_i4, 7_i4, 6_i4, 5_i4, 4_i4, 3_i4, 2_i4, 1_i4]
  type(test_suite) :: suite
  call suite%run('orderpack_dp', test_orderpack_dp)
  call suite%run('orderpack_sp', test_orderpack_sp)
  call suite%run('orderpack_sort_i4', test_orderpack_sort_i4)
  call suite%run('orderpack_inssor_small', test_orderpack_inssor_small)
  call suite%run('orderpack_inssor_character', test_orderpack_inssor_character)
  call suite%run('orderpack_indmed_i4', test_orderpack_indmed_i4)
  call suite%finish()

contains
  
  ! Double precision
  !> \brief Check double-precision sorting, ranking, and medians.
  subroutine test_orderpack_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp),    dimension(10) :: dat1, dat2
    real(dp),    dimension(5) :: dat3
    integer(i4) :: ii(10), idx

    ! sort
    dat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    dat2 = dat1(10:1:-1)
    call refsor(dat2)
    call test%assert_equal(dat2, dat1, 'refsor sorts descending input')
    dat2 = dat1(10:1:-1)
    call mrgrnk(dat2, ii)
    call test%assert_equal(ii, descending_indices, 'mrgrnk returns sorting indices')
    ! sort aliases
    dat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    dat2 = dat1(10:1:-1)
    call sort(dat2)
    call test%assert_equal(dat2, dat1, 'sort sorts descending input')
    dat2 = dat1(10:1:-1)
    ii = sort_index(dat2)
    call test%assert_equal(ii, descending_indices, 'sort_index returns sorting indices')
 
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
    integer(i4) :: ii(10), idx
  
    ! sort
    sat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    sat2 = sat1(10:1:-1)
    call refsor(sat2)
    call test%assert_equal(sat2, sat1, 'refsor sorts descending input')
    sat2 = sat1(10:1:-1)
    call mrgrnk(sat2, ii)
    call test%assert_equal(ii, descending_indices, 'mrgrnk returns sorting indices')
    ! sort aliases
    sat1 = (/ 1., 2., 3., 4., 5., 6., 7., 8., 9., 10. /)
    sat2 = sat1(10:1:-1)
    call sort(sat2)
    call test%assert_equal(sat2, sat1, 'sort sorts descending input')
    sat2 = sat1(10:1:-1)
    ii = sort_index(sat2)
    call test%assert_equal(ii, descending_indices, 'sort_index returns sorting indices')

    ! median
    call test%assert_equal(omedian(sat1), 5.5_sp)
    sat3 = [11.0_sp,  1.0_sp,  7.0_sp,  3.0_sp,  5.0_sp]
    call indmed(sat3, idx)
    call test%assert_equal(idx, 5_i4)

  end subroutine test_orderpack_sp

  !> \brief Check sorting of integer indices for a 31-point SCE sub-complex.
  subroutine test_orderpack_sort_i4(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: i
    integer(i4), parameter :: expected(31) = [(2_i4 * i - 1_i4, i = 1_i4, 31_i4)]
    integer(i4) :: indices(31)

    indices = expected(31:1:-1)
    call sort(indices)
    call test%assert_equal(indices, expected, 'sort orders sub-complex indices')
  end subroutine test_orderpack_sort_i4

  !> \brief Exercise empty and single-element inputs for each insertion-sort overload.
  subroutine test_orderpack_inssor_small(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp) :: double_values(1)
    real(sp) :: single_values(1)
    integer(i4) :: integer_values(1)
    character :: character_values(1)

    double_values = 2.0_dp
    single_values = 3.0_sp
    integer_values = 4_i4
    character_values = 'a'

    call inssor(double_values(:0))
    call inssor(single_values(:0))
    call inssor(integer_values(:0))
    call inssor(character_values(:0))

    call inssor(double_values)
    call inssor(single_values)
    call inssor(integer_values)
    call inssor(character_values)
    call test%assert_equal(double_values(1), 2.0_dp, 'double-precision singleton')
    call test%assert_equal(single_values(1), 3.0_sp, 'single-precision singleton')
    call test%assert_equal(integer_values(1), 4_i4, 'integer singleton')
    call test%assert_equal(character_values(1), 'a', 'character singleton')
  end subroutine test_orderpack_inssor_small

  !> \brief Check insertion sort for character values with duplicates.
  subroutine test_orderpack_inssor_character(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character :: values(5)

    values = ['z', 'y', 'b', 'y', 'a']
    call inssor(values)
    call test%assert_all(values == ['a', 'b', 'y', 'y', 'z'], 'inssor orders character values')
  end subroutine test_orderpack_inssor_character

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
