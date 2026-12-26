!> \file mo_unittest.f90
!> \copybrief mo_unittest

!> \brief Assertions and suite execution for standalone Fortran unit tests.
!! A suite runs named routines in order and reports failures to the standard error unit.
!! Assertions record failures and return to the routine. Call \ref test_suite::finish
!! once after running all cases to report the result to the test process.
!> \copyright Copyright 2026, the CHS Developers.
!! FORCES is released under the LGPLv3+ license \license_note
!> \ingroup f_core
module mo_unittest
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: error_unit
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_is_nan
  use mo_kind, only: i1, i2, i4, i8, sp, dp

  implicit none
  private
  public :: test_case, test_suite

  !> \brief Name and assertion result owned by one test case.
  type :: test_case
    private
    character(:), allocatable :: name
    integer(i4) :: failures = 0_i4
  contains
    procedure :: assert_true => test_case_assert_true
    procedure :: assert_false => test_case_assert_false
    procedure :: assert_all => test_case_assert_all
    procedure :: assert_any => test_case_assert_any
    procedure :: assert_none => test_case_assert_none
    procedure :: failed => test_case_failed
    procedure, private :: assert_equal_i1 => test_case_assert_equal_i1
    procedure, private :: assert_equal_i2 => test_case_assert_equal_i2
    procedure, private :: assert_equal_i4 => test_case_assert_equal_i4
    procedure, private :: assert_equal_i8 => test_case_assert_equal_i8
    procedure, private :: assert_equal_logical => test_case_assert_equal_logical
    procedure, private :: assert_equal_sp => test_case_assert_equal_sp
    procedure, private :: assert_equal_dp => test_case_assert_equal_dp
    procedure, private :: assert_equal_character => test_case_assert_equal_character
    !> \brief Check exact numeric or logical equality for matching shapes or a scalar reference, or compare scalar text.
    !! Real comparisons use intrinsic equality with no tolerance.
    generic :: assert_equal => assert_equal_i1, assert_equal_i2, assert_equal_i4, assert_equal_i8, &
      assert_equal_logical, assert_equal_sp, assert_equal_dp, assert_equal_character
    procedure, private :: assert_close_sp => test_case_assert_close_sp
    procedure, private :: check_tolerance_sp => test_case_check_tolerance_sp
    procedure, private :: assert_close_dp => test_case_assert_close_dp
    procedure, private :: check_tolerance_dp => test_case_check_tolerance_dp
    !> \brief Compare finite reals against a matching shape or a scalar reference with an inclusive absolute tolerance.
    generic :: assert_close => assert_close_sp, assert_close_dp
    procedure, private :: assert_greater_i1 => test_case_assert_greater_i1
    procedure, private :: assert_greater_i2 => test_case_assert_greater_i2
    procedure, private :: assert_greater_i4 => test_case_assert_greater_i4
    procedure, private :: assert_greater_i8 => test_case_assert_greater_i8
    procedure, private :: assert_greater_sp => test_case_assert_greater_sp
    procedure, private :: assert_greater_dp => test_case_assert_greater_dp
    !> \brief Require each numeric value to be greater than its same-kind scalar or matching-shape bound.
    generic :: assert_greater => &
      assert_greater_i1, assert_greater_i2, assert_greater_i4, assert_greater_i8, &
      assert_greater_sp, assert_greater_dp
    procedure, private :: assert_greater_equal_i1 => test_case_assert_greater_equal_i1
    procedure, private :: assert_greater_equal_i2 => test_case_assert_greater_equal_i2
    procedure, private :: assert_greater_equal_i4 => test_case_assert_greater_equal_i4
    procedure, private :: assert_greater_equal_i8 => test_case_assert_greater_equal_i8
    procedure, private :: assert_greater_equal_sp => test_case_assert_greater_equal_sp
    procedure, private :: assert_greater_equal_dp => test_case_assert_greater_equal_dp
    !> \brief Require each numeric value to be greater than or equal to its same-kind scalar or matching-shape bound.
    generic :: assert_greater_equal => &
      assert_greater_equal_i1, assert_greater_equal_i2, assert_greater_equal_i4, assert_greater_equal_i8, &
      assert_greater_equal_sp, assert_greater_equal_dp
    procedure, private :: assert_less_i1 => test_case_assert_less_i1
    procedure, private :: assert_less_i2 => test_case_assert_less_i2
    procedure, private :: assert_less_i4 => test_case_assert_less_i4
    procedure, private :: assert_less_i8 => test_case_assert_less_i8
    procedure, private :: assert_less_sp => test_case_assert_less_sp
    procedure, private :: assert_less_dp => test_case_assert_less_dp
    !> \brief Require each numeric value to be less than its same-kind scalar or matching-shape bound.
    generic :: assert_less => &
      assert_less_i1, assert_less_i2, assert_less_i4, assert_less_i8, &
      assert_less_sp, assert_less_dp
    procedure, private :: assert_less_equal_i1 => test_case_assert_less_equal_i1
    procedure, private :: assert_less_equal_i2 => test_case_assert_less_equal_i2
    procedure, private :: assert_less_equal_i4 => test_case_assert_less_equal_i4
    procedure, private :: assert_less_equal_i8 => test_case_assert_less_equal_i8
    procedure, private :: assert_less_equal_sp => test_case_assert_less_equal_sp
    procedure, private :: assert_less_equal_dp => test_case_assert_less_equal_dp
    !> \brief Require each numeric value to be less than or equal to its same-kind scalar or matching-shape bound.
    generic :: assert_less_equal => &
      assert_less_equal_i1, assert_less_equal_i2, assert_less_equal_i4, assert_less_equal_i8, &
      assert_less_equal_sp, assert_less_equal_dp
    procedure, private :: fail => test_case_fail
    procedure, private :: fail_mismatch => test_case_fail_mismatch
    procedure, private :: check_shape => test_case_check_shape
  end type test_case

  abstract interface
    !> \brief Run a case or fixture hook and record assertions in the supplied result.
    subroutine test_routine(test)
      import :: test_case
      type(test_case), intent(inout) :: test !< Result owned by the suite for this invocation.
    end subroutine test_routine
  end interface

  !> \brief Run cases with optional fixtures and count assertion failures.
  type :: test_suite
    private
    integer(i4) :: cases_run = 0_i4
    integer(i4) :: cases_failed = 0_i4
    integer(i4) :: assertions_failed = 0_i4
    procedure(test_routine), pointer, nopass :: setup => null() !< Borrowed per-case setup hook.
    procedure(test_routine), pointer, nopass :: teardown => null() !< Borrowed per-case teardown hook.
  contains
    procedure :: set_fixture => test_suite_set_fixture
    procedure :: run => test_suite_run
    procedure :: finish => test_suite_finish
  end type test_suite

contains

  !> \brief Replace the per-case setup and teardown hooks.
  !! An omitted hook clears the corresponding procedure pointer. The hooks must
  !! remain callable while registered. Teardown must handle a partially initialized fixture.
  subroutine test_suite_set_fixture(self, setup, teardown)
    class(test_suite), intent(inout) :: self
    procedure(test_routine), optional :: setup !< Prepare each case with its fresh result.
    procedure(test_routine), optional :: teardown !< Clean up after each case, including a failed setup.

    nullify(self%setup, self%teardown)
    if (present(setup)) self%setup => setup
    if (present(teardown)) self%teardown => teardown
  end subroutine test_suite_set_fixture

  !> \brief Run a named routine with a fresh case result and count its failures.
  !! A failed setup skips the routine. Teardown runs before the suite tallies failures.
  subroutine test_suite_run(self, name, routine)
    class(test_suite), intent(inout) :: self
    character(len=*), intent(in) :: name !< Label printed with failed assertions.
    procedure(test_routine) :: routine !< Test routine to run after successful setup.
    type(test_case) :: test

    test%name = name
    if (associated(self%setup)) call self%setup(test)
    if (.not. test%failed()) call routine(test)
    if (associated(self%teardown)) call self%teardown(test)
    self%cases_run = self%cases_run + 1_i4
    if (test%failed()) self%cases_failed = self%cases_failed + 1_i4
    self%assertions_failed = self%assertions_failed + test%failures
  end subroutine test_suite_run

  !> \brief Return silently on success, or print a summary and terminate with status 1.
  subroutine test_suite_finish(self)
    class(test_suite), intent(in) :: self

    if (self%cases_failed == 0_i4) return
    write(error_unit, '(i0,a,i0,a,i0,a)') self%cases_failed, ' of ', self%cases_run, &
      ' cases failed (', self%assertions_failed, ' failed assertions)'
    flush(error_unit)
    ! The suite already printed its failures. Use normal termination with a nonzero status.
    stop 1
  end subroutine test_suite_finish

  !> \brief Return whether any assertion has failed in this case.
  logical function test_case_failed(self)
    class(test_case), intent(in) :: self

    test_case_failed = self%failures > 0_i4
  end function test_case_failed

  !> \brief Record a failure if the condition is false.
  subroutine test_case_assert_true(self, condition, message)
    class(test_case), intent(inout) :: self
    logical, intent(in) :: condition !< Condition that must be true.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    if (.not. condition) call self%fail('expected true, actual false', message)
  end subroutine test_case_assert_true

  !> \brief Record a failure if the condition is true.
  subroutine test_case_assert_false(self, condition, message)
    class(test_case), intent(inout) :: self
    logical, intent(in) :: condition !< Condition that must be false.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    if (condition) call self%fail('expected false, actual true', message)
  end subroutine test_case_assert_false

  !> \brief Require every element to be true. An empty mask passes.
  subroutine test_case_assert_all(self, mask, message)
    class(test_case), intent(inout) :: self
    logical, intent(in), contiguous, target :: mask(..) !< Logical values to check.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    call self%assert_equal_logical(mask, .true., message)
  end subroutine test_case_assert_all

  !> \brief Require at least one true element. An empty mask fails.
  subroutine test_case_assert_any(self, mask, message)
    class(test_case), intent(inout) :: self
    logical, intent(in), contiguous, target :: mask(..) !< Logical values to check.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: extents(:)
    integer(i8) :: n
    logical, pointer :: view(:) ! Local read-only view.

    extents = shape(mask, kind=i8)
    if (any(extents < 0_i8)) then
      call self%fail('cannot check an assumed-size mask with unknown extent', message)
      return
    end if
    n = 0_i8
    if (all(extents /= 0_i8)) then
      n = product(extents)
      call c_f_pointer(c_loc(mask), view, [n])
      if (any(view)) return
    end if
    call self%fail('expected at least one true element, 0 of ' // integer_text(n) // ' elements are true', message)
  end subroutine test_case_assert_any

  !> \brief Require every element to be false. An empty mask passes.
  subroutine test_case_assert_none(self, mask, message)
    class(test_case), intent(inout) :: self
    logical, intent(in), contiguous, target :: mask(..) !< Logical values to check.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    call self%assert_equal_logical(mask, .false., message)
  end subroutine test_case_assert_none

  !> \brief Compare scalar character values using Fortran's blank-padding rules.
  subroutine test_case_assert_equal_character(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    character(len=*), intent(in) :: actual !< Text under test.
    character(len=*), intent(in) :: expected !< Reference text.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    if (actual /= expected) call self%fail_mismatch(1_i8, shape(actual, kind=i8), &
      '"' // actual // '"', '"' // expected // '"', message)
  end subroutine test_case_assert_equal_character

  !> \brief Check exact equality of integer(i1) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_i1(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    integer(i1), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i1), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i1), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i1) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_equal_i1

  !> \brief Check exact equality of integer(i2) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_i2(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    integer(i2), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i2), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i2), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i2) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_equal_i2

  !> \brief Check exact equality of integer(i4) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_i4(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    integer(i4), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i4), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i4), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i4) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_equal_i4

  !> \brief Check exact equality of integer(i8) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_i8(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i8), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i8), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i8) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_equal_i8

  !> \brief Check exact equality of logical values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_logical(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    logical, intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    logical, intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    logical, pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    logical :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view .eqv. expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view .eqv. expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, merge('true ', 'false', actual_value), &
      merge('true ', 'false', expected_value), message)
  end subroutine test_case_assert_equal_logical

  !> \brief Check exact equality of real(sp) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_sp(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      real_text_sp(expected_value), &
      message)
  end subroutine test_case_assert_equal_sp

  !> \brief Check exact equality of real(dp) values.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_equal_dp(self, actual, expected, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view == expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view == expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      real_text_dp(expected_value), &
      message)
  end subroutine test_case_assert_equal_dp

  !> \brief Compare sp reals using an inclusive absolute tolerance.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_close_sp(self, actual, expected, tolerance, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    real(sp), intent(in) :: tolerance !< Finite, nonnegative absolute tolerance per element.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (.not. self%check_tolerance_sp(tolerance, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_match_sp(actual_view, expected_view(1), tolerance), .false., dim=1, kind=i8)
    else
      i = findloc(reals_match_sp(actual_view, expected_view, tolerance), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      real_text_sp(expected_value), &
      message, real_mismatch_detail_sp(actual_value, expected_value, tolerance))
  end subroutine test_case_assert_close_sp

  !> \brief Compare dp reals using an inclusive absolute tolerance.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_close_dp(self, actual, expected, tolerance, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: expected(..) !< Scalar or matching-shape reference.
    real(dp), intent(in) :: tolerance !< Finite, nonnegative absolute tolerance per element.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(expected, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (.not. self%check_tolerance_dp(tolerance, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(expected), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_match_dp(actual_view, expected_view(1), tolerance), .false., dim=1, kind=i8)
    else
      i = findloc(reals_match_dp(actual_view, expected_view, tolerance), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      real_text_dp(expected_value), &
      message, real_mismatch_detail_dp(actual_value, expected_value, tolerance))
  end subroutine test_case_assert_close_dp

  !> \brief Require each integer(i1) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_i1(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i1), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i1), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i1), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i1) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view > expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view > expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '> ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_i1

  !> \brief Require each integer(i2) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_i2(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i2), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i2), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i2), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i2) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view > expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view > expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '> ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_i2

  !> \brief Require each integer(i4) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_i4(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i4), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i4), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i4), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i4) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view > expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view > expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '> ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_i4

  !> \brief Require each integer(i8) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_i8(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i8), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i8), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i8) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view > expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view > expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '> ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_i8

  !> \brief Require each real(sp) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_sp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_greater_sp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_greater_sp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      '> ' // real_text_sp(expected_value), &
      message)
  end subroutine test_case_assert_greater_sp

  !> \brief Require each real(dp) value to be greater than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_dp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_greater_dp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_greater_dp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      '> ' // real_text_dp(expected_value), &
      message)
  end subroutine test_case_assert_greater_dp

  !> \brief Require each integer(i1) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_i1(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i1), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i1), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i1), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i1) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view >= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view >= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '>= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_equal_i1

  !> \brief Require each integer(i2) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_i2(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i2), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i2), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i2), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i2) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view >= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view >= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '>= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_equal_i2

  !> \brief Require each integer(i4) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_i4(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i4), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i4), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i4), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i4) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view >= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view >= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '>= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_equal_i4

  !> \brief Require each integer(i8) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_i8(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i8), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i8), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i8) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view >= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view >= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '>= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_greater_equal_i8

  !> \brief Require each real(sp) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_sp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_greater_equal_sp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_greater_equal_sp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      '>= ' // real_text_sp(expected_value), &
      message)
  end subroutine test_case_assert_greater_equal_sp

  !> \brief Require each real(dp) value to be greater than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_greater_equal_dp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_greater_equal_dp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_greater_equal_dp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      '>= ' // real_text_dp(expected_value), &
      message)
  end subroutine test_case_assert_greater_equal_dp

  !> \brief Require each integer(i1) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_i1(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i1), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i1), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i1), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i1) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view < expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view < expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '< ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_i1

  !> \brief Require each integer(i2) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_i2(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i2), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i2), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i2), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i2) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view < expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view < expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '< ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_i2

  !> \brief Require each integer(i4) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_i4(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i4), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i4), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i4), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i4) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view < expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view < expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '< ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_i4

  !> \brief Require each integer(i8) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_i8(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i8), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i8), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i8) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view < expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view < expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '< ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_i8

  !> \brief Require each real(sp) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_sp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_less_sp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_less_sp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      '< ' // real_text_sp(expected_value), &
      message)
  end subroutine test_case_assert_less_sp

  !> \brief Require each real(dp) value to be less than its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_dp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_less_dp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_less_dp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      '< ' // real_text_dp(expected_value), &
      message)
  end subroutine test_case_assert_less_dp

  !> \brief Require each integer(i1) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_i1(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i1), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i1), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i1), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i1) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view <= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view <= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '<= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_equal_i1

  !> \brief Require each integer(i2) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_i2(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i2), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i2), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i2), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i2) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view <= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view <= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '<= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_equal_i2

  !> \brief Require each integer(i4) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_i4(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i4), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i4), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i4), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i4) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view <= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view <= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '<= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_equal_i4

  !> \brief Require each integer(i8) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_i8(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    integer(i8), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    integer(i8), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    integer(i8) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(actual_view <= expected_view(1), .false., dim=1, kind=i8)
    else
      i = findloc(actual_view <= expected_view, .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, integer_text(int(actual_value, i8)), &
      '<= ' // integer_text(int(expected_value, i8)), message)
  end subroutine test_case_assert_less_equal_i8

  !> \brief Require each real(sp) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_sp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(sp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(sp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(sp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(sp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_less_equal_sp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_less_equal_sp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_sp(actual_value), &
      '<= ' // real_text_sp(expected_value), &
      message)
  end subroutine test_case_assert_less_equal_sp

  !> \brief Require each real(dp) value to be less than or equal to its bound.
  !! Report the first mismatch in Fortran array order using the actual value's subscripts.
  subroutine test_case_assert_less_equal_dp(self, actual, bound, message)
    class(test_case), intent(inout) :: self
    real(dp), intent(in), contiguous, target :: actual(..) !< Scalar or array under test.
    real(dp), intent(in), contiguous, target :: bound(..) !< Scalar or matching-shape reference.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    integer(i8), allocatable :: actual_shape(:), expected_shape(:)
    integer(i8) :: i, actual_size, expected_size
    real(dp), pointer :: actual_view(:), expected_view(:) ! Local read-only views.
    real(dp) :: actual_value, expected_value

    actual_shape = shape(actual, kind=i8)
    expected_shape = shape(bound, kind=i8)
    if (.not. self%check_shape(actual_shape, expected_shape, message)) return
    if (any(actual_shape == 0_i8)) return
    ! A scalar has an empty shape vector, whose product is one.
    actual_size = product(actual_shape)
    expected_size = product(expected_shape)
    call c_f_pointer(c_loc(actual), actual_view, [actual_size])
    call c_f_pointer(c_loc(bound), expected_view, [expected_size])
    if (size(expected_shape) == 0) then
      i = findloc(reals_less_equal_dp(actual_view, expected_view(1)), .false., dim=1, kind=i8)
    else
      i = findloc(reals_less_equal_dp(actual_view, expected_view), .false., dim=1, kind=i8)
    end if
    if (i == 0_i8) return
    actual_value = actual_view(i)
    expected_value = expected_view(min(i, expected_size))
    call self%fail_mismatch(i, actual_shape, real_text_dp(actual_value), &
      '<= ' // real_text_dp(expected_value), &
      message)
  end subroutine test_case_assert_less_equal_dp


  !> \brief Check that both shapes are known and match unless the reference is scalar.
  logical function test_case_check_shape(self, actual, expected, message) result(valid)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in) :: actual(:) !< Extents under test, empty for a scalar.
    integer(i8), intent(in) :: expected(:) !< Reference extents, empty for a scalar.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    valid = .false.
    if (any(actual < 0_i8) .or. any(expected < 0_i8)) then
      call self%fail('cannot compare an assumed-size array with unknown extent', message)
      return
    end if
    valid = size(expected) == 0
    if (size(actual) == size(expected)) valid = all(actual == expected)
    if (.not. valid) call self%fail('expected shape [' // extent_list(expected) // &
      '], actual shape [' // extent_list(actual) // ']', message)
  end function test_case_check_shape

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_greater_sp(actual, bound) result(matches)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual > bound
  end function reals_greater_sp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_greater_equal_sp(actual, bound) result(matches)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual >= bound
  end function reals_greater_equal_sp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_less_sp(actual, bound) result(matches)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual < bound
  end function reals_less_sp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_less_equal_sp(actual, bound) result(matches)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual <= bound
  end function reals_less_equal_sp

  !> \brief Validate a tolerance and record a diagnostic if it is invalid.
  logical function test_case_check_tolerance_sp(self, tolerance, message) result(valid)
    class(test_case), intent(inout) :: self
    real(sp), intent(in) :: tolerance !< Absolute tolerance to validate.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    valid = ieee_is_finite(tolerance)
    if (valid) valid = tolerance >= 0.0_sp
    if (.not. valid) call self%fail('invalid absolute tolerance ' // real_text_sp(tolerance), message)
  end function test_case_check_tolerance_sp

  !> \brief Check whether two finite values are within the absolute tolerance.
  pure elemental logical function reals_match_sp(actual, expected, tolerance) result(matches)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: expected !< Reference value.
    real(sp), intent(in) :: tolerance !< Validated absolute tolerance.

    matches = .false.
    if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) return
    if (difference_overflows_sp(actual, expected)) return
    matches = abs(actual - expected) <= tolerance
  end function reals_match_sp

  !> \brief Check whether subtracting two finite values could overflow.
  pure logical function difference_overflows_sp(actual, expected) result(overflows)
    real(sp), intent(in) :: actual !< Finite value under test.
    real(sp), intent(in) :: expected !< Finite reference value.
    real(sp) :: larger, smaller

    overflows = .false.
    if ((actual < 0.0_sp) .eqv. (expected < 0.0_sp)) return
    larger = max(abs(actual), abs(expected))
    smaller = min(abs(actual), abs(expected))
    overflows = smaller > huge(actual) - larger
  end function difference_overflows_sp

  !> \brief Format the difference and tolerance for a real mismatch.
  function real_mismatch_detail_sp(actual, expected, tolerance) result(detail)
    real(sp), intent(in) :: actual !< Value under test.
    real(sp), intent(in) :: expected !< Reference value.
    real(sp), intent(in) :: tolerance !< Validated absolute tolerance.
    character(:), allocatable :: detail

    if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) then
      detail = 'difference unavailable for nonfinite operands'
    else if (difference_overflows_sp(actual, expected)) then
      detail = 'difference exceeds representable range'
    else
      detail = 'difference ' // real_text_sp(abs(actual - expected))
    end if
    detail = detail // ', absolute tolerance ' // real_text_sp(tolerance)
  end function real_mismatch_detail_sp

  !> \brief Format a finite or nonfinite real value for a diagnostic.
  pure function real_text_sp(value) result(text)
    real(sp), intent(in) :: value !< Value to format.
    character(:), allocatable :: text
    character(len=32) :: buffer

    write(buffer, '(es16.8e2)') value
    text = trim(adjustl(buffer))
  end function real_text_sp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_greater_dp(actual, bound) result(matches)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual > bound
  end function reals_greater_dp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_greater_equal_dp(actual, bound) result(matches)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual >= bound
  end function reals_greater_equal_dp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_less_dp(actual, bound) result(matches)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual < bound
  end function reals_less_dp

  !> \brief Check whether an ordered pair satisfies the comparison.
  pure elemental logical function reals_less_equal_dp(actual, bound) result(matches)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: bound !< Comparison bound.

    matches = .false.
    if (ieee_is_nan(actual) .or. ieee_is_nan(bound)) return
    matches = actual <= bound
  end function reals_less_equal_dp

  !> \brief Validate a tolerance and record a diagnostic if it is invalid.
  logical function test_case_check_tolerance_dp(self, tolerance, message) result(valid)
    class(test_case), intent(inout) :: self
    real(dp), intent(in) :: tolerance !< Absolute tolerance to validate.
    character(len=*), optional, intent(in) :: message !< Description of the check.

    valid = ieee_is_finite(tolerance)
    if (valid) valid = tolerance >= 0.0_dp
    if (.not. valid) call self%fail('invalid absolute tolerance ' // real_text_dp(tolerance), message)
  end function test_case_check_tolerance_dp

  !> \brief Check whether two finite values are within the absolute tolerance.
  pure elemental logical function reals_match_dp(actual, expected, tolerance) result(matches)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: expected !< Reference value.
    real(dp), intent(in) :: tolerance !< Validated absolute tolerance.

    matches = .false.
    if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) return
    if (difference_overflows_dp(actual, expected)) return
    matches = abs(actual - expected) <= tolerance
  end function reals_match_dp

  !> \brief Check whether subtracting two finite values could overflow.
  pure logical function difference_overflows_dp(actual, expected) result(overflows)
    real(dp), intent(in) :: actual !< Finite value under test.
    real(dp), intent(in) :: expected !< Finite reference value.
    real(dp) :: larger, smaller

    overflows = .false.
    if ((actual < 0.0_dp) .eqv. (expected < 0.0_dp)) return
    larger = max(abs(actual), abs(expected))
    smaller = min(abs(actual), abs(expected))
    overflows = smaller > huge(actual) - larger
  end function difference_overflows_dp

  !> \brief Format the difference and tolerance for a real mismatch.
  function real_mismatch_detail_dp(actual, expected, tolerance) result(detail)
    real(dp), intent(in) :: actual !< Value under test.
    real(dp), intent(in) :: expected !< Reference value.
    real(dp), intent(in) :: tolerance !< Validated absolute tolerance.
    character(:), allocatable :: detail

    if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) then
      detail = 'difference unavailable for nonfinite operands'
    else if (difference_overflows_dp(actual, expected)) then
      detail = 'difference exceeds representable range'
    else
      detail = 'difference ' // real_text_dp(abs(actual - expected))
    end if
    detail = detail // ', absolute tolerance ' // real_text_dp(tolerance)
  end function real_mismatch_detail_dp

  !> \brief Format a finite or nonfinite real value for a diagnostic.
  pure function real_text_dp(value) result(text)
    real(dp), intent(in) :: value !< Value to format.
    character(:), allocatable :: text
    character(len=32) :: buffer

    write(buffer, '(es25.16e3)') value
    text = trim(adjustl(buffer))
  end function real_text_dp

  !> \brief Format an integer without padding.
  pure function integer_text(value) result(text)
    integer(i8), intent(in) :: value !< Value to format.
    character(:), allocatable :: text
    character(len=20) :: buffer

    write(buffer, '(i0)') value
    text = trim(buffer)
  end function integer_text

  !> \brief Report a comparison mismatch using the actual value's one-based subscripts.
  subroutine test_case_fail_mismatch(self, index, extents, actual, expected, message, extra)
    class(test_case), intent(inout) :: self
    integer(i8), intent(in) :: index !< Position in the flattened comparison.
    integer(i8), intent(in) :: extents(:) !< Extents of the actual value, empty for a scalar.
    character(len=*), intent(in) :: actual !< Formatted value under test.
    character(len=*), intent(in) :: expected !< Formatted reference value and any comparison operator.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    character(len=*), optional, intent(in) :: extra !< Additional comparison detail.
    integer(i8) :: subscripts(size(extents)), offset
    integer :: dim
    character(:), allocatable :: detail

    detail = 'expected ' // trim(expected) // ', actual ' // trim(actual)
    if (present(extra)) detail = detail // ', ' // extra
    select case (size(extents))
    case (1)
      detail = 'index ' // integer_text(index) // ', ' // detail
    case (2:)
      offset = index - 1_i8
      do dim = 1, size(extents)
        subscripts(dim) = mod(offset, extents(dim)) + 1_i8
        offset = offset / extents(dim)
      end do
      detail = 'index (' // extent_list(subscripts) // '), ' // detail
    end select
    call self%fail(detail, message)
  end subroutine test_case_fail_mismatch

  !> \brief Format a list of extents or subscripts.
  function extent_list(values) result(text)
    integer(i8), intent(in) :: values(:) !< Values to list in order.
    character(:), allocatable :: text
    integer :: dim

    text = ''
    do dim = 1, size(values)
      if (dim > 1) text = text // ', '
      text = text // integer_text(values(dim))
    end do
  end function extent_list

  !> \brief Count a failed assertion and print the details to standard error.
  subroutine test_case_fail(self, detail, message)
    class(test_case), intent(inout) :: self
    character(len=*), intent(in) :: detail !< Assertion diagnostic.
    character(len=*), optional, intent(in) :: message !< Description of the check.
    character(:), allocatable :: heading

    self%failures = self%failures + 1_i4
    heading = 'FAIL'
    if (allocated(self%name)) heading = heading // ' ' // self%name
    if (present(message)) heading = heading // ' / ' // message
    write(error_unit, '(a,/,2x,a)') heading, detail
    flush(error_unit)
  end subroutine test_case_fail

end module mo_unittest
