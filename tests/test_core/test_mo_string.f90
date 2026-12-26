program test_mo_string
  use mo_unittest, only: test_case, test_suite
  use, intrinsic :: ieee_arithmetic, only: ieee_get_underflow_mode, ieee_is_negative, ieee_positive_inf, &
    ieee_set_underflow_mode, ieee_support_denormal, ieee_support_underflow_control, ieee_value
  use, intrinsic :: ieee_exceptions, only: ieee_get_halting_mode, ieee_overflow, ieee_support_halting, ieee_underflow
  use mo_datetime, only: puredate, puretime, datetime
  use mo_kind, only: i1, i2, i4, i8, sp, dp, spc, dpc, lgt, mold_i1, mold_i2, mold_i4, mold_i8, mold_sp, mold_dp, &
    mold_spc, mold_dpc, mold_lgt, mold_char
  use mo_string, only: string
  use mo_string_conversion, only: parse_value, STRING_OK, STRING_ERR_SYNTAX, STRING_ERR_RANGE

  implicit none

  type(test_suite) :: suite
  call suite%run('formatted_output', test_formatted_output)
  call suite%run('exact_storage', test_exact_storage)
  call suite%run('elemental_operators', test_elemental_operators)
  call suite%run('manipulation_and_search', test_manipulation_and_search)
  call suite%run('transfer_allocations', test_transfer_allocations)
  call suite%run('integer_kinds', test_integer_kinds)
  call suite%run('typed_array_diagnostics', test_typed_array_diagnostics)
  call suite%run('invalid_numeric_tokens', test_invalid_numeric_tokens)
  call suite%run('real_round_trips', test_real_round_trips)
  call suite%run('signed_zero_round_trips', test_signed_zero_round_trips)
  call suite%run('real_range_errors', test_real_range_errors)
  call suite%run('datetime_conversion', test_datetime_conversion)
  call suite%run('date_and_time_conversion', test_date_and_time_conversion)
  call suite%run('mold_kinds', test_mold_kinds)
  call suite%finish()

contains

  !> \brief Check formatted output for strings.
  subroutine test_formatted_output(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: values(3)
    character(32) :: output, errmsg
    integer :: stat

    values(1) = ' a  '
    values(2) = ''
    write(output, '(a,3(dt,a),i0)', iostat=stat) '[', values(1), '][', values(2), '][', values(3), ']', 42
    call test%assert_equal(stat, 0)
    if (stat == 0) then
      call test%assert_equal(trim(output), '[ a  ][][]42')
    end if

    values(1) = 'two words'
    write(output, *, iostat=stat) values(1)
    call test%assert_equal(stat, 0)
    if (stat == 0) then
      call test%assert_equal(trim(adjustl(output)), 'two words')
    end if

    errmsg = ''
    write(output, '(dt(4))', iostat=stat, iomsg=errmsg) values(1)
    call test%assert_greater(stat, 0)
    call test%assert_greater(len_trim(errmsg), 0)
  end subroutine test_formatted_output

  !> \brief Preserve string content and allocation through assignment and clearing.
  subroutine test_exact_storage(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: value, duplicate
    character(:), allocatable :: chars
    character(*), parameter :: sample = ' 0042' // achar(9) // achar(10) // 'ä '
    integer :: stat
    character(32) :: errmsg

    call test%assert_true(value%is_empty())
    call test%assert_equal(value%len_trim(), 0)
    chars = value%str()
    call test%assert_true(allocated(chars))
    if (allocated(chars)) call test%assert_equal(len(chars), 0)
    stat = -1
    errmsg = 'stale'
    call value%get(chars, stat, errmsg)
    call test%assert_true(allocated(chars))
    if (allocated(chars)) call test%assert_equal(len(chars), 0)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_equal(errmsg, '')

    value = '  '
    call test%assert_false(value%is_empty())
    call test%assert_true(value == '')
    call test%assert_false(value%equals(''))
    value = string(sample)
    chars = value%str()
    call test%assert_equal(len(chars), len(sample))
    call test%assert_equal(chars, sample)
    duplicate = value
    value = value
    call test%assert_true(value%equals(sample))
    call value%set(repeat('x', 8192))
    call test%assert_equal(value%len(), 8192)
    call test%assert_true(duplicate%equals(sample))
    call duplicate%get(chars, stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(allocated(chars), "copied text allocated")
    if (allocated(chars)) then
      call test%assert_equal(len(chars), len(sample))
      call test%assert_equal(chars, sample)
    end if
    call duplicate%clear()
    call test%assert_true(duplicate%is_empty())
  end subroutine test_exact_storage

  !> \brief Check elemental comparison and concatenation on string arrays.
  subroutine test_elemental_operators(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: words(2, 2), same(2, 2), later(2, 2), combined(2, 2)
    type(string), allocatable :: varying(:), copied(:)

    words = string(reshape(['a ', 'ab', 'a ', 'ab'], [2, 2]))
    same = words
    later = 'z'
    call test%assert_all(words == same)
    call test%assert_all(words == reshape(['a ', 'ab', 'a ', 'ab'], [2, 2]))
    call test%assert_all(reshape(['a ', 'ab', 'a ', 'ab'], [2, 2]) == words)
    call test%assert_all(words /= later .and. words /= 'z' .and. 'z' /= words)
    call test%assert_all(words < later .and. words < 'z' .and. 'a' < later)
    call test%assert_all(words <= same .and. words <= 'ab' .and. 'a' <= words)
    call test%assert_all(later > words .and. later > 'a' .and. 'z' > words)
    call test%assert_all(same >= words .and. words >= 'a' .and. 'ab' >= words)

    combined = ' ' // words // same // ' '
    call test%assert_all(combined%len() == 6)
    call test%assert_true(combined(1,1)%equals(' a a  '))
    call test%assert_true(combined(2,1)%equals(' abab '))
    call test%assert_true(words(1,1) == 'a')
    call test%assert_false(words(1,1)%equals('a'))
    call test%assert_true(words(1,1)%equals(string('a'), exact=.false.))

    varying = [string('q'), string('longer'), string('')]
    copied = varying
    varying = [string('changed')]
    call test%assert_equal(size(varying), 1)
    call test%assert_all(copied%len() == [1, 6, 0])
    call copied%clear()
    call test%assert_all(copied%is_empty())
  end subroutine test_elemental_operators

  !> \brief Check string transformations and searches.
  subroutine test_manipulation_and_search(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text, transformed(2), words(2), empty
    character(*), parameter :: utf8 = 'ä'

    words = [string(' Aa' // utf8 // '  '), string('Bb ')]
    transformed = words%to_lower()
    call test%assert_true(transformed(1)%equals(' aa' // utf8 // '  '))
    call test%assert_true(transformed(2)%equals('bb '))
    transformed = words%to_upper()
    call test%assert_true(transformed(1)%equals(' AA' // utf8 // '  '))
    transformed = words%substring(2, [3, 10])
    call test%assert_true(transformed(1)%equals('Aa'))
    call test%assert_true(transformed(2)%equals('b '))

    text = ' aba '
    transformed(1) = text%substring(-2, 2)
    transformed(2) = text%substring(4, 3)
    call test%assert_true(transformed(1)%equals(' a'))
    call test%assert_true(transformed(2)%is_empty())
    transformed(1) = empty%substring(1, 2)
    call test%assert_true(transformed(1)%is_empty())
    transformed(1) = text%trim()
    call test%assert_true(transformed(1)%equals(' aba'))
    transformed(1) = text%adjustl()
    call test%assert_true(transformed(1)%equals('aba  '))
    transformed(1) = text%adjustr()
    call test%assert_true(transformed(1)%equals('  aba'))
    call test%assert_equal(text%index('a'), 2)
    call test%assert_equal(text%index(string('a'), back=.true.), 4)
    call test%assert_equal(text%scan(string('ab')), 2)
    call test%assert_equal(text%scan('ab', back=.true.), 4)
    call test%assert_equal(text%verify(' a'), 3)
    call test%assert_equal(text%verify(string(' b'), back=.true.), 4)
    call test%assert_equal(empty%index(''), 1)
    call test%assert_equal(empty%scan('a'), 0)
    call test%assert_equal(empty%verify(''), 0)
  end subroutine test_manipulation_and_search

  !> \brief Check ownership transfer for allocated and unallocated strings.
  subroutine test_transfer_allocations(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: value
    character(:), allocatable :: buffer
    integer :: source, destination

    do destination = 0, 2
      do source = 0, 2
        call value%clear()
        if (destination == 1) value = ''
        if (destination == 2) value = 'old'
        if (allocated(buffer)) deallocate(buffer)
        if (source == 1) buffer = ''
        if (source == 2) buffer = '  new  '
        call value%move_from(buffer)
        call test%assert_false(allocated(buffer))
        if (source == 2) then
          call test%assert_true(value%equals('  new  '))
        else
          call test%assert_true(value%is_empty())
        end if
        if (destination == 1) buffer = ''
        if (destination == 2) buffer = 'old'
        call value%move_to(buffer)
        call test%assert_true(value%is_empty())
        call test%assert_true(allocated(buffer) .eqv. (source /= 0))
        if (.not. allocated(buffer)) cycle
        if (source == 1) then
          call test%assert_equal(len(buffer), 0)
        else if (source == 2) then
          call test%assert_equal(len(buffer), 7)
          call test%assert_equal(buffer, '  new  ')
        end if
      end do
    end do
  end subroutine test_transfer_allocations

  !> \brief Check integer conversion boundaries for each supported kind.
  subroutine test_integer_kinds(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    intrinsic :: not
    type(string) :: text
    integer(i1) :: small
    integer(i2) :: medium
    integer(i4) :: large
    integer(i8) :: wide
    integer :: stat, wide_stat

    text = '+00127'
    call text%get(small, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(small == huge(0_i1))
    text = '128'
    call text%get(small, stat)
    call test%assert_equal(stat, STRING_ERR_RANGE)
    text = '-32768'
    call text%get(medium, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(medium == not(huge(0_i2)))
    text = '-32769'
    call text%get(medium, stat)
    call test%assert_equal(stat, STRING_ERR_RANGE)
    text = '2147483647'
    call text%get(large, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(large == huge(0_i4))
    text = '2147483648'
    call text%get(large, stat)
    call test%assert_equal(stat, STRING_ERR_RANGE)
    call text%get(wide, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(wide == 2147483648_i8)
    text = '9223372036854775808'
    call text%get(wide, stat)
    call test%assert_equal(stat, STRING_ERR_RANGE)
    text = '-9223372036854775808'
    call text%get(wide, wide_stat)
    call test%assert_equal(wide_stat, STRING_OK)
    if (wide_stat == STRING_OK) call test%assert_true(wide == not(huge(0_i8)))

    call text%set(not(huge(0_i1)), stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(text%equals('-128'))
    call text%set(huge(0_i2), stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(text%equals('32767'))
    call text%set(not(huge(0_i4)), stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(text%equals('-2147483648'))
    if (wide_stat == STRING_OK) then
      call text%set(wide, stat)
      call test%assert_equal(stat, STRING_OK)
      call test%assert_true(text%equals('-9223372036854775808'))
    end if
  end subroutine test_integer_kinds

  !> \brief Check typed array conversion and per-element diagnostics.
  subroutine test_typed_array_diagnostics(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text(2, 2), empty(0), scalar
    integer :: stat(2, 2), empty_stat(0), single_stat
    real(dp) :: results(2, 2), empty_values(0), single
    logical(lgt) :: flag
    character(16) :: errmsg(2, 2)
    character(0) :: zero_width
    character(:), allocatable :: buffer

    text(1,1) = achar(9) // '1.25 '
    text(2,1) = '1 2'
    text(1,2) = '+5.D-1'
    text(2,2) = '1,2'
    errmsg = 'stale'
    call text%get(results, stat, errmsg)
    call test%assert_equal(reshape(stat, [4]), [STRING_OK, STRING_ERR_SYNTAX, STRING_OK, STRING_ERR_SYNTAX])
    if (stat(1,1) == STRING_OK .and. stat(1,2) == STRING_OK) then
      call test%assert_true(results(1,1) == 1.25_dp .and. results(1,2) == 0.5_dp)
    end if
    call test%assert_equal(errmsg(1,1), '')
    call test%assert_equal(errmsg(2,1), 'invalid syntax')
    call empty%get(empty_values, empty_stat)
    call empty%set(empty_values, empty_stat)

    scalar = '2*1'
    buffer = '????????'
    call scalar%get(single, errmsg=buffer)
    call test%assert_equal(len(buffer), 8)
    call test%assert_equal(buffer, 'invalid ')
    call scalar%get(single, single_stat, zero_width)
    call test%assert_equal(single_stat, STRING_ERR_SYNTAX)
    scalar = achar(9) // '.TrUe.' // achar(9)
    call scalar%get(flag, errmsg=buffer)
    call test%assert_equal(buffer, '')
    if (buffer == '') call test%assert_true(flag)
    call scalar%set(.false._lgt)
    call test%assert_true(scalar%equals('false'))
    scalar = '1'
    call scalar%get(flag, single_stat)
    call test%assert_equal(single_stat, STRING_ERR_SYNTAX)
  end subroutine test_typed_array_diagnostics

  !> \brief Reject invalid integer and real tokens.
  subroutine test_invalid_numeric_tokens(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), parameter :: invalid_reals(*) = [character(8) :: '', '.', '+', '1d', '1D+', '1D.2', '1-2', &
      '1_000', '1/2', '2*1', '1 !note', '1,2', '1 2', '1.2.3', '4' // achar(10)]
    character(*), parameter :: invalid_integers(*) = [character(5) :: '', '-', '4.2', '3d1', '1 2', '1,2', '2*1', '/']
    real(sp) :: reals(size(invalid_reals))
    integer(i4) :: integers(size(invalid_integers))
    integer :: real_stat(size(invalid_reals)), int_stat(size(invalid_integers))

    call parse_value(invalid_reals, reals, real_stat)
    call parse_integers_pure(invalid_integers, integers, int_stat)
    call test%assert_all(real_stat == STRING_ERR_SYNTAX)
    call test%assert_all(int_stat == STRING_ERR_SYNTAX)
  end subroutine test_invalid_numeric_tokens

  !> \brief Round-trip real values across supported kinds and ranges.
  subroutine test_real_round_trips(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text, texts(2)
    real(sp) :: single
    real(dp) :: double, largest, subnormal, values(2)
    integer :: stat, subnormal_set_stat, subnormal_get_stat, statuses(2)
    logical :: gradual, controls_underflow
    character(32) :: errmsg(2)

    call text%set(huge(0.0_sp), stat)
    call test%assert_equal(stat, STRING_OK)
    call text%get(single, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(single == huge(0.0_sp))
    largest = huge(0.0_dp)
    call text%set(largest, stat)
    call test%assert_equal(stat, STRING_OK)
    call text%get(double, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(double == largest)
    if (ieee_support_denormal(0.0_dp)) then
      controls_underflow = ieee_support_underflow_control(0.0_dp)
      if (controls_underflow) then
        call ieee_get_underflow_mode(gradual)
        call ieee_set_underflow_mode(.true.)
      end if
      subnormal = transfer(1_i8, 0.0_dp)
      call text%set(subnormal, subnormal_set_stat)
      call text%get(double, subnormal_get_stat)
      if (controls_underflow) call ieee_set_underflow_mode(gradual)
      call test%assert_equal(subnormal_set_stat, STRING_OK)
      call test%assert_equal(subnormal_get_stat, STRING_OK)
      if (subnormal_get_stat == STRING_OK) call test%assert_equal(transfer(double, 0_i8), 1_i8)
    end if
    texts = 'original'
    values = [1.5_dp, ieee_value(0.0_dp, ieee_positive_inf)]
    call texts%set(values, statuses, errmsg)
    call test%assert_equal(statuses(1), STRING_OK)
    call test%assert_equal(statuses(2), STRING_ERR_RANGE)
    call test%assert_equal(errmsg(1), '')
    call test%assert_equal(errmsg(2), 'value out of range')
    call test%assert_true(texts(2)%equals('original'))
    call texts(1)%get(double, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(double == 1.5_dp)
    text = '-NaN'
    call text%get(double, stat)
    call test%assert_equal(stat, STRING_ERR_RANGE)
  end subroutine test_real_round_trips

  !> \brief Preserve the sign of real zeros through conversion.
  subroutine test_signed_zero_round_trips(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text
    real(sp) :: single
    real(dp) :: double
    integer :: stat

    text = '-0.0e1000'
    call text%get(single, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(single == 0.0_sp .and. ieee_is_negative(single))
    if (stat /= STRING_OK) return
    call text%set(single, stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(text%equals('-0'))
    call text%get(double, stat)
    call test%assert_equal(stat, STRING_OK)
    if (stat == STRING_OK) call test%assert_true(double == 0.0_dp .and. ieee_is_negative(double))
    if (stat /= STRING_OK) return
    call text%set(double, stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(text%equals('-0'))
  end subroutine test_signed_zero_round_trips

  !> \brief Detect out-of-range real conversions.
  subroutine test_real_range_errors(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp) :: values(2)
    integer :: stat(2)
    logical :: halting

    if (ieee_support_halting(ieee_overflow)) then
      call ieee_get_halting_mode(ieee_overflow, halting)
      if (halting) return
    end if
    if (ieee_support_halting(ieee_underflow)) then
      call ieee_get_halting_mode(ieee_underflow, halting)
      if (halting) return
    end if
    call parse_value(['1e+999', '1e-999'], values, stat)
    call test%assert_equal(stat, [STRING_ERR_RANGE, STRING_ERR_RANGE])
  end subroutine test_real_range_errors

  pure subroutine parse_integers_pure(text, value, stat)
    character(*), intent(in) :: text(:)
    integer(i4), intent(out) :: value(:)
    integer, intent(out) :: stat(:)

    call parse_value(text, value, stat)
  end subroutine parse_integers_pure

  !> \brief Check timestamp conversion and per-element errors.
  subroutine test_datetime_conversion(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text(2)
    type(datetime) :: values(2), expected
    integer :: stat(2)

    text = [string('2000-2-29T3:04'), string('2001-02-29')]
    call text%get(values, stat)
    expected = datetime(2000, 2, 29, 3, 4)
    call test%assert_equal(stat(1), STRING_OK)
    call test%assert_equal(stat(2), STRING_ERR_RANGE)
    if (stat(1) /= STRING_OK) return
    call test%assert_true(values(1) == expected)
    values(2) = expected
    values(2)%month = 13_i4
    call text%set(values, stat)
    call test%assert_equal(stat(1), STRING_OK)
    call test%assert_equal(stat(2), STRING_ERR_RANGE)
    call test%assert_true(text(1)%equals('2000-02-29 03:04:00'))
    call test%assert_true(text(2)%equals('2001-02-29'))
  end subroutine test_datetime_conversion

  !> \brief Check date and time conversion and error reporting.
  subroutine test_date_and_time_conversion(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(string) :: text(2)
    type(puredate) :: dates(2)
    type(puretime) :: times(2)
    integer :: stat(2)
    character(32) :: errmsg(2)

    text = [string('2000-2-29'), string('1900-2-29')]
    call text%get(dates, stat)
    call test%assert_equal(stat, [STRING_OK, STRING_ERR_RANGE])
    if (stat(1) /= STRING_OK) return
    call test%assert_true(dates(1) == puredate(2000_i4, 2_i4, 29_i4))
    dates(2) = dates(1)
    dates(2)%year = 1900_i4
    call text%set(dates, stat, errmsg)
    call test%assert_equal(stat, [STRING_OK, STRING_ERR_RANGE])
    call test%assert_equal(errmsg(2), 'value out of range')
    call test%assert_true(text(1)%equals('2000-02-29'))
    call test%assert_true(text(2)%equals('1900-2-29'))

    text = [string('3:04'), string('03:04:00Z')]
    call text%get(times, stat, errmsg)
    call test%assert_equal(stat, [STRING_OK, STRING_ERR_SYNTAX])
    call test%assert_equal(errmsg(1), '')
    call test%assert_equal(errmsg(2), 'invalid syntax')
    if (stat(1) /= STRING_OK) return
    call test%assert_true(times(1) == puretime(3_i4, 4_i4, 0_i4))
    times(2) = times(1)
    times(2)%hour = 24_i4
    call text%set(times, stat)
    call test%assert_equal(stat, [STRING_OK, STRING_ERR_RANGE])
    call test%assert_true(text(1)%equals('03:04:00'))
    call test%assert_true(text(2)%equals('03:04:00Z'))
  end subroutine test_date_and_time_conversion

  !> \brief Check the public kind-specific mold values.
  subroutine test_mold_kinds(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer, parameter :: kinds(*) = [kind(mold_i1), kind(mold_i2), kind(mold_i4), kind(mold_i8), &
      kind(mold_sp), kind(mold_dp), kind(mold_spc), kind(mold_dpc), kind(mold_lgt)]
    character(len(mold_char)), parameter :: empty = mold_char

    call test%assert_all(kinds == [i1, i2, i4, i8, sp, dp, spc, dpc, lgt])
    call test%assert_equal(len(empty), 0)
  end subroutine test_mold_kinds

end program test_mo_string
