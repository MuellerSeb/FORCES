program check_mo_unittest
  use, intrinsic :: iso_fortran_env, only: output_unit
  use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf
  use mo_kind, only: i1, i2, i4, i8, sp, dp
  use mo_logging, only: log_level, log_unit, log_unit_error
  use mo_unittest, only: test_case, test_suite
  implicit none

  type(test_suite) :: suite
  character(len=16) :: mode
  integer(i8), parameter :: large_integer = 9007199254740992_i8

  call get_command_argument(1, mode)
  select case (mode)
  case ('pass')
    call suite%run('passing checks', passing_checks)
    call suite%run('passing comparisons', passing_comparisons)
  case ('fail')
    ! Assertion diagnostics must reach stderr regardless of the application logger.
    log_level = 0
    log_unit = output_unit
    log_unit_error = output_unit
    call suite%run('shape mismatches', shape_mismatches)
    call suite%run('value mismatches', value_mismatches)
    call suite%run('logical assertions', logical_failures)
    call suite%run('invalid comparisons', invalid_comparisons)
    call suite%run('comparison failures', comparison_failures)
    call suite%run('precondition', precondition)
    call suite%run('passing checks', passing_checks)
  case ('fixtures')
    call suite%set_fixture(setup=fixture_setup_failure, teardown=fixture_teardown_failure)
    call suite%run('fixture setup', precondition)
    call suite%set_fixture(teardown=fixture_teardown_failure)
    call suite%run('fixture early return', precondition)
    call suite%run('fixture teardown', passing_checks)
    call suite%set_fixture()
    call suite%run('fixture cleared', passing_checks)
  case default
    error stop 'check_mo_unittest expects pass, fail, or fixtures'
  end select
  call suite%finish()

contains

  !> \brief Exercise scalar, array, and mixed-rank comparisons that should pass.
  subroutine passing_checks(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: integers(4) = [1_i4, -1_i4, 3_i4, -1_i4]
    real(dp), parameter :: reals(4) = [1.125_dp, 0.0_dp, -3.125_dp, 0.0_dp]
    integer(i4) :: matrix(4,2)
    integer(i4) :: empty_integers(0)
    real(dp) :: empty_reals(0)
    real(sp) :: infinity
    logical :: mask(4), empty_mask(0, 2)

    mask = [.false., .true., .false., .true.]
    call test%assert_true(.true.)
    call test%assert_false(.false.)
    ! Pass strided sections as expressions so the assertions retain their shape.
    call test%assert_all((mask(2::2)))
    call test%assert_all(empty_mask)
    call test%assert_none((mask(::2)))
    call test%assert_none(empty_mask)
    call test%assert_any(mask)
    call test%assert_any(.true.)
    call test%assert_equal('field ', 'field')
    call test%assert_equal('', '')
    call test%assert_equal([-7_i1, -7_i1], -7_i1)
    call test%assert_equal(reshape([1_i2, 2_i2], [1, 2]), reshape([1_i2, 2_i2], [1, 2]))
    call test%assert_equal(42_i4, 42_i4)
    call test%assert_equal((integers(::2)), [1_i4, 3_i4])
    matrix = reshape([integers, 5_i4, -1_i4, 7_i4, -1_i4], [4,2])
    call test%assert_equal((matrix(::2,:)), reshape([1_i4, 3_i4, 5_i4, 7_i4], [2,2]), 'Strided matrix shape')
    call test%assert_equal(empty_integers, empty_integers)
    call test%assert_equal(reshape([1_i4, 1_i4], [1, 1, 2]), 1_i4)
    call test%assert_equal(empty_integers, 0_i4)
    call test%assert_equal(large_integer, large_integer)
    call test%assert_equal([.true., .false.], [.true., .false.])
    infinity = ieee_value(0.0_sp, ieee_positive_inf)
    call test%assert_equal(infinity, infinity)
    call test%assert_equal([-0.0_dp, 0.0_dp], 0.0_dp)
    call test%assert_close([0.875_sp, 1.125_sp], 1.0_sp, 0.125_sp)
    call test%assert_close(1.125_dp, 1.0_dp, 0.125_dp)
    call test%assert_close((reals(::2)), [1.0_dp, -3.0_dp], 0.125_dp, 'Inclusive elementwise tolerance')
    call test%assert_close(reshape(reals, [2, 2]), reshape(reals, [2, 2]), 0.0_dp)
    call test%assert_close(reshape([1.125_dp, 0.875_dp], [2, 1]), 1.0_dp, 0.125_dp)
    call test%assert_close(empty_reals, empty_reals, 0.0_dp)
    call test%assert_close(empty_reals, 0.0_dp, 0.0_dp)
  end subroutine passing_checks

  !> \brief Check ordered comparisons for every supported numeric kind.
  subroutine passing_comparisons(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: matrix(4, 2) = reshape([2_i4, 0_i4, 3_i4, 0_i4, 4_i4, 0_i4, 5_i4, 0_i4], [4, 2])
    integer(i4) :: empty_integers(0, 2)
    real(sp) :: infinity

    call test%assert_greater(2_i1, 1_i1)
    call test%assert_greater_equal(1_i1, 1_i1)
    call test%assert_less(1_i1, 2_i1)
    call test%assert_less_equal(2_i1, 2_i1)
    call test%assert_greater(2_i2, 1_i2)
    call test%assert_greater_equal(1_i2, 1_i2)
    call test%assert_less(1_i2, 2_i2)
    call test%assert_less_equal(2_i2, 2_i2)
    call test%assert_greater(2_i4, 1_i4)
    call test%assert_greater_equal(1_i4, 1_i4)
    call test%assert_greater_equal(2_i4, 1_i4)
    call test%assert_less(1_i4, 2_i4)
    call test%assert_less_equal(2_i4, 2_i4)
    call test%assert_less_equal(1_i4, 2_i4)
    call test%assert_greater(large_integer + 1_i8, large_integer)
    call test%assert_greater_equal(large_integer, large_integer)
    call test%assert_less(large_integer, large_integer + 1_i8)
    call test%assert_less_equal(large_integer, large_integer)
    call test%assert_greater(2.0_sp, 1.0_sp)
    call test%assert_greater_equal(1.0_sp, 1.0_sp)
    call test%assert_less(1.0_sp, 2.0_sp)
    call test%assert_less_equal(2.0_sp, 2.0_sp)
    call test%assert_greater(2.0_dp, 1.0_dp)
    call test%assert_greater_equal(-0.0_dp, 0.0_dp)
    call test%assert_less(1.0_dp, 2.0_dp)
    call test%assert_less_equal(2.0_dp, 2.0_dp)

    infinity = ieee_value(0.0_sp, ieee_positive_inf)
    call test%assert_greater(infinity, huge(0.0_sp))
    call test%assert_less(-infinity, -huge(0.0_sp))
    call test%assert_greater((matrix(::2, :)), bound=reshape([1_i4, 2_i4, 3_i4, 4_i4], [2, 2]))
    call test%assert_greater_equal(reshape([1_i2, 2_i2], [1, 1, 2]), 1_i2)
    call test%assert_less([1.0_sp, 2.0_sp], [2.0_sp, infinity])
    call test%assert_less_equal([1.0_dp, 2.0_dp], 2.0_dp)
    call test%assert_greater(empty_integers, 0_i4)
    call test%assert_less(empty_integers, empty_integers)
  end subroutine passing_comparisons

  !> \brief Check bound diagnostics, strict boundaries, and unordered NaN operands.
  subroutine comparison_failures(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_greater(5_i4, 5_i4, 'Strict lower bound')
    call test%assert_greater_equal(0.5_dp, 1.0_dp, 'Inclusive lower bound')
    call test%assert_less(1.0_sp, 1.0_sp, 'Strict upper bound')
    call test%assert_less_equal(large_integer + 1_i8, large_integer, 'Inclusive upper bound')
    call test%assert_greater(1.0_dp, ieee_value(0.0_dp, ieee_quiet_nan), 'NaN bound')
    call test%assert_less(ieee_value(0.0_sp, ieee_quiet_nan), 0.0_sp, 'NaN actual')
    call test%assert_greater([3_i4, 2_i4, 1_i4], 2_i4, 'Scalar bound for vector')
    call test%assert_less_equal(reshape([1_i4, 8_i4, 7_i4, 9_i4], [2, 2]), &
      reshape([1_i4, 6_i4, 2_i4, 9_i4], [2, 2]), 'Elementwise matrix bound')
    call test%assert_less_equal([1.0_sp, ieee_value(0.0_sp, ieee_quiet_nan)], 2.0_sp, 'NaN in vector')
    call test%assert_greater_equal(1_i4, [1_i4], 'Array bound for scalar')
    call test%assert_greater_equal([1_i4, 2_i4], reshape([1_i4, 2_i4], [1, 2]), 'Ordered comparison rank mismatch')
    call test%assert_less(reshape([1_i4, 2_i4], [2, 1]), reshape([3_i4, 4_i4], [1, 2]), 'Ordered comparison extent mismatch')
  end subroutine comparison_failures

  !> \brief Reject unequal shapes even when both arrays have the same size.
  subroutine shape_mismatches(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp) :: empty_reals(0)

    call test%assert_equal([9_i4, 2_i4], [1_i4], 'Integer shape mismatch')
    call test%assert_close([1.0_dp], [1.0_dp, 2.0_dp], 0.0_dp, 'Real shape mismatch')
    call test%assert_equal([1_i4, 2_i4], reshape([1_i4, 2_i4], [1, 2]), 'Integer rank mismatch')
    call test%assert_close(reshape([1.0_dp, 2.0_dp], [2, 1]), reshape([1.0_dp, 2.0_dp], [1, 2]), &
      0.0_dp, 'Real extent mismatch')
    call test%assert_equal(1_i4, [1_i4], 'Integer scalar actual')
    call test%assert_close(0.0_dp, empty_reals, 0.0_dp, 'Real scalar actual')
  end subroutine shape_mismatches

  !> \brief Report the first mismatch using the actual value's subscripts.
  subroutine value_mismatches(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(-8_i1, -7_i1, 'I1 scalar mismatch')
    call test%assert_equal([256_i2, 257_i2], 256_i2, 'I2 vector mismatch')
    call test%assert_equal([1_i4, 9_i4, 8_i4], [1_i4, 2_i4, 3_i4], 'Integer vector mismatch')
    call test%assert_equal([large_integer, large_integer + 1_i8], large_integer, 'I8 vector mismatch')
    call test%assert_equal([.false., .true.], .false., 'Logical vector mismatch')
    call test%assert_equal([1.0_sp, 2.0_sp], 1.0_sp, 'SP exact mismatch')
    call test%assert_equal(1.0_dp + epsilon(1.0_dp), 1.0_dp, 'DP exact mismatch')
    call test%assert_close([1.125_sp, 2.25_sp], [1.0_sp, 2.0_sp], 0.125_sp, 'SP vector mismatch')
    call test%assert_close([1.125_dp, 2.25_dp, 5.0_dp], [1.0_dp, 2.0_dp, 3.0_dp], 0.125_dp, 'Real vector mismatch')
    call test%assert_equal(reshape([0_i4, 9_i4, 8_i4, 0_i4], [2, 2]), 0_i4, 'Integer matrix mismatch')
    call test%assert_close(reshape([0.0_dp, 0.0_dp, 2.0_dp, 3.0_dp], [2, 2]), 0.0_dp, 0.0_dp, 'Real matrix mismatch')
    call test%assert_equal('river ', 'reach', 'Character mismatch')
  end subroutine value_mismatches

  !> \brief Exercise the diagnostics for scalar conditions and logical masks.
  subroutine logical_failures(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    logical :: empty_mask(0, 2)

    call test%assert_false(.true., 'False condition')
    call test%assert_all(reshape([.true., .true., .false., .false.], [2, 2]), 'All mask')
    call test%assert_none([.true., .true.], 'None mask')
    call test%assert_any([.false., .false.], 'Any mask')
    call test%assert_any(empty_mask, 'Any empty mask')
  end subroutine logical_failures

  subroutine invalid_comparisons(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp) :: nan

    nan = ieee_value(0.0_dp, ieee_quiet_nan)
    call test%assert_equal(nan, nan, 'NaN exact mismatch')
    call test%assert_close(1.0_dp, nan, 0.0_dp, 'NaN reference')
    call test%assert_close(1.0_dp, 1.0_dp, -1.0_dp, 'Negative tolerance')
    call test%assert_close(1.0_dp, 1.0_dp, nan, 'NaN tolerance')
    call test%assert_close(huge(0.0_sp), -huge(0.0_sp), 0.0_sp, 'SP unrepresentable difference')
    call test%assert_close(huge(0.0_dp), -huge(0.0_dp), 0.0_dp, 'Unrepresentable difference')
  end subroutine invalid_comparisons

  subroutine precondition(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_true(.false., 'Unmet precondition')
    if (test%failed()) return
    call test%assert_true(.false., 'Unexpected dependent check')
  end subroutine precondition

  !> \brief Record a setup failure before the case body can run.
  subroutine fixture_setup_failure(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_true(.false., 'Setup fixture failure')
  end subroutine fixture_setup_failure

  !> \brief Record a teardown failure as evidence that cleanup ran.
  subroutine fixture_teardown_failure(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_true(.false., 'Teardown fixture failure')
  end subroutine fixture_teardown_failure

end program check_mo_unittest
