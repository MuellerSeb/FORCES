program test_mo_datetime
  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, dp
  use mo_datetime, only: datetime, timedelta, puredate, puretime, one_hour, one_day, one_week, is_leap_year
  use mo_datetime, only: days_in_month, now, today, currently, zero_delta, one_minute, one_second
  use mo_datetime, only: day_seconds, hour_seconds, day_minutes, hour_minutes, day_hours, minute_seconds
  use mo_datetime, only: midday, midnight, day_hour
  use mo_datetime, only: parse_date, parse_time, parse_datetime
  use mo_string_conversion, only: STRING_OK, STRING_ERR_SYNTAX, STRING_ERR_RANGE

  implicit none

  type(test_suite) :: suite
  call suite%run('formatted_output', test_formatted_output)
  call suite%run('checked_datetime', test_checked_datetime)
  call suite%run('checked_date_and_time', test_checked_date_and_time)
  call suite%run('datetime_types', test_datetime_types)
  call suite%finish()

contains

  !> \brief Check formatted output for date and time types.
  subroutine test_formatted_output(test)
    use mo_string, only: string

    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(datetime) :: timestamp
    type(puredate) :: date
    type(puretime) :: time
    type(string) :: label
    character(64) :: output, errmsg
    character(19) :: timestamp_text
    integer :: stat

    timestamp = datetime(2000_i4, 2_i4, 29_i4, 1_i4, 2_i4, 3_i4)
    date = timestamp%date()
    time = timestamp%time()
    label = 'start'
    write(output, '(dt,1x,dt,1x,dt,1x,dt)', iostat=stat) label, date, time, timestamp
    call test%assert_equal(stat, 0)
    if (stat == 0) then
      call test%assert_equal(trim(output), 'start 2000-02-29 01:02:03 2000-02-29 01:02:03')
    end if

    write(output, *, iostat=stat) timestamp
    call test%assert_equal(stat, 0)
    if (stat == 0) then
      call test%assert_equal(trim(adjustl(output)), '2000-02-29 01:02:03')
    end if

    write(timestamp_text, '(dt)', iostat=stat) timestamp
    call test%assert_equal(stat, 0)
    if (stat == 0) then
      call test%assert_equal(timestamp_text, '2000-02-29 01:02:03')
    end if

    errmsg = ''
    write(output, '(dt"custom")', iostat=stat, iomsg=errmsg) date
    call test%assert_greater(stat, 0)
    call test%assert_greater(len_trim(errmsg), 0)
  end subroutine test_formatted_output

  !> \brief Check parsing and error reporting for timestamps.
  subroutine test_checked_datetime(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), parameter :: abbreviated(*) = [character(24) :: '1992-10-8 15:15:42', '1992-10-08T15:15', &
      '1992-10-08 15', '1992-10-08', '1992-10', '1992', '1992-10T15:15', '1992 15:15']
    character(*), parameter :: invalid_dates(*) = [character(24) :: '0000-1-1', '10000-1-1', '2026-13', '2026-0', &
      '1900-02-29', '2026-04-31', '2026-1-0', '2026-01-01 24', '2026-1-1T15:60', '2026-1-1T15:16:60']
    character(*), parameter :: malformed(*) = [character(32) :: '', '-', '2026-', '2026--01', '2026-1-1-1', '2026T', &
      '2026T15:', '2026T:15', '2026T15:01:02:03', '2026T15:00:00Z', '2026T15:00:00.1', &
      '2026T15:00:00+02:00', '2026-01-01  09:00:00', '2026-01-01 09:00:00 junk', '2026-1,2']
    type(datetime) :: parsed(size(abbreviated)), expected, one
    integer :: status(size(abbreviated)), stat, i
    character(32) :: errmsg

    call parse_datetime(abbreviated, parsed, status)
    call test%assert_equal(status, STRING_OK)
    do i = 1, size(abbreviated)
      expected = datetime(abbreviated(i))
      call test%assert_true(parsed(i) == expected, trim(abbreviated(i)))
    end do
    do i = 1, size(invalid_dates)
      call parse_datetime(invalid_dates(i), one, stat, errmsg)
      call test%assert_equal(stat, STRING_ERR_RANGE, trim(invalid_dates(i)))
      call test%assert_equal(errmsg, 'value out of range', trim(invalid_dates(i)))
    end do
    do i = 1, size(malformed)
      call parse_datetime(malformed(i), one, stat, errmsg)
      call test%assert_equal(stat, STRING_ERR_SYNTAX, trim(malformed(i)))
      call test%assert_equal(errmsg, 'invalid syntax', trim(malformed(i)))
    end do
    call parse_datetime(achar(9) // ' 2000-2-29T1:2:3 ' // achar(9), one, stat, errmsg)
    expected = datetime(2000, 2, 29, 1, 2, 3)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_equal(errmsg, '')
    call test%assert_true(one == expected)
    call parse_datetime('1', one, stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(one == datetime(1))
    call parse_datetime('9999-12-31T23:59:59', one, stat)
    call test%assert_equal(stat, STRING_OK)
    call test%assert_true(one == datetime(9999, 12, 31, 23, 59, 59))
  end subroutine test_checked_datetime

  !> \brief Check parsing and error reporting for dates and times.
  subroutine test_checked_date_and_time(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), parameter :: date_text(*) = [character(24) :: '1', '9999-12-31', '2000-2', &
      '1900-02-29', '10000', '2000-2-', '2000-2-29T1:00', '']
    character(*), parameter :: time_text(*) = [character(16) :: '0', '23:59:59', achar(9) // ' 1:2 ', &
      '24', '1:2:60', '1:2:', '1:2:3.0', '']
    type(puredate) :: dates(size(date_text))
    type(puretime) :: times(size(time_text))
    integer, parameter :: expected(*) = [STRING_OK, STRING_OK, STRING_OK, STRING_ERR_RANGE, STRING_ERR_RANGE, &
      STRING_ERR_SYNTAX, STRING_ERR_SYNTAX, STRING_ERR_SYNTAX]
    integer :: stat(size(expected))
    character(32) :: errmsg(size(expected))

    call parse_date(date_text, dates, stat, errmsg)
    call test%assert_equal(stat, expected)
    call test%assert_equal(dates(1)%str(), '0001-01-01')
    call test%assert_equal(dates(2)%str(), '9999-12-31')
    call test%assert_equal(dates(3)%str(), '2000-02-01')
    call test%assert_equal(errmsg(1), '')
    call test%assert_equal(errmsg(4), 'value out of range')

    call parse_time(time_text, times, stat, errmsg)
    call test%assert_equal(stat, expected)
    call test%assert_equal(times(1)%str(), '00:00:00')
    call test%assert_equal(times(2)%str(), '23:59:59')
    call test%assert_equal(times(3)%str(), '01:02:00')
    call test%assert_equal(errmsg(1), '')
    call test%assert_equal(errmsg(6), 'invalid syntax')
  end subroutine test_checked_date_and_time

  !> \brief Check date, time, and duration operations.
  subroutine test_datetime_types(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(datetime) :: date1, date2, date3, date4, date5
    type(puredate) :: day1, day2
    type(puretime) :: time1, time2
    type(timedelta) :: delta, delta1, a_day
    character(:), allocatable :: string
    real(dp) :: julian, julian2

    a_day = one_day()
    date1 = datetime(2003, 2, 28)
    date2 = datetime(2003, 2, 27)
    date3 = datetime(2000, 2, 29)
    date4 = now()
    string = date4%str()
    delta = timedelta(days=1, seconds=-100000)
    delta1 = timedelta(1_i4, 20265_i4)

    call test%assert_close(one_week() / one_day(), 7.0_dp, real(0.0001, dp))

    call test%assert_true((one_day() / 24.0_dp) == one_hour())
    call test%assert_true((one_day() * 1.23456_dp) == delta1)
    call test%assert_true((one_day() * 1.23456_dp) == (1.23456_dp * one_day()))
    call test%assert_true((one_day() * 100000_i4) == (one_day() * 100000._dp))
    call test%assert_true((one_week() / (-7_i4)) == (-1_i4 * one_day()))

    call test%assert_false(is_leap_year(1900))
    call test%assert_false(is_leap_year(1901))
    call test%assert_false(is_leap_year(1902))
    call test%assert_false(is_leap_year(1903))
    call test%assert_true(is_leap_year(1904))
    call test%assert_true(is_leap_year(2000))

    call test%assert_true((date1 - date2) == one_day())
    call test%assert_true((date1 - date3) == timedelta(1095_i4))
    call test%assert_true((date3 - date2) == timedelta(-1094_i4))
    call test%assert_false(date1 < date2)
    call test%assert_false(date1 <= date2)
    call test%assert_true(date1 > date2)
    call test%assert_true(date1 >= date2)
    call test%assert_false(date1 == date2)
    call test%assert_true(date1 /= date2)
    call test%assert_true(date1 == date1)

    call test%assert_true(a_day%abs() == one_day())
    call test%assert_true(delta%abs() >= zero_delta())
    call test%assert_true(delta%abs() > delta)
    call test%assert_true(delta1 < (2.0_dp * delta1))
    call test%assert_true(delta1 <= (2.0_dp * delta1))
    call test%assert_true((2_i4 * delta1) > delta1)
    call test%assert_true((2_i4 * delta1) >= delta1)
    call test%assert_true(+delta == delta)
    call test%assert_true(-delta /= delta)
    call test%assert_equal(int(delta%total_seconds(), i4), -13600_i4)
    call test%assert_true(date1+delta < date1)
    call test%assert_true(date1+delta == delta+date1)
    call test%assert_true(date1-delta > date1)
    call test%assert_true((delta+delta) == (2*delta))
    call test%assert_true((14*one_day()) == (2*one_week()))

    call test%assert_equal(days_in_month(1900, 2), 28)
    call test%assert_equal(days_in_month(2000, 2), 29)
    call test%assert_equal(days_in_month(2000, 4), 30)
    call test%assert_equal(days_in_month(2000, 8), 31)

    day1 = date1%date()
    call test%assert_equal(day1%weekday(), 5)
    call test%assert_equal(date1%weekday(), 5)
    call test%assert_equal(date2%weekday(), 4)
    call test%assert_equal(date3%weekday(), 2)

    call test%assert_true(date4 == datetime(string))

    date4 = datetime(2023_i4, 2_i4, 10_i4, 4_i4, 5_i4, 6_i4)
    time2 = currently()

    time1 = date4%time()
    time2 = time2%replace(hour=time1%hour, minute=time1%minute, second=time1%second)
    call test%assert_true(time1 == time2)
    call test%assert_false(time1 /= time2)
    time2 = time2%replace(hour=time2%hour+1)
    call test%assert_true(time1 /= time2)
    call test%assert_true(time1 < time2)
    call test%assert_true(time2 > time1)
    call test%assert_true(time1 <= time2)
    call test%assert_true(time2 >= time1)

    call test%assert_false(time1%is_new_minute())
    call test%assert_false(date4%is_new_minute())
    date4%second = 0_i4
    time1 = date4%time()
    call test%assert_true(time1%is_new_minute())
    call test%assert_true(date4%is_new_minute())

    call test%assert_false(time1%is_new_hour())
    call test%assert_false(date4%is_new_hour())
    date4%minute = 0_i4
    time1 = date4%time()
    call test%assert_true(time1%is_new_hour())
    call test%assert_true(date4%is_new_hour())

    call test%assert_false(time1%is_new_day())
    call test%assert_false(date4%is_new_day())
    date4%hour = 0_i4
    time1 = date4%time()
    call test%assert_true(time1%is_new_day())
    call test%assert_true(date4%is_new_day())

    day1 = date4%date()

    call test%assert_false(day1%is_new_week())
    call test%assert_false(date4%is_new_week())
    date4 = date4 - timedelta(days=date4%weekday()-1_i4)
    day1 = date4%date()
    call test%assert_true(day1%is_new_week())
    call test%assert_true(date4%is_new_week())

    call test%assert_false(day1%is_new_month())
    call test%assert_false(date4%is_new_month())
    date4%day = 1_i4
    day1 = date4%date()
    call test%assert_true(day1%is_new_month())
    call test%assert_true(date4%is_new_month())

    call test%assert_false(day1%is_new_year())
    call test%assert_false(date4%is_new_year())
    date4%month = 1_i4
    day1 = date4%date()
    call test%assert_true(day1%is_new_year())
    call test%assert_true(date4%is_new_year())

    ! more string tests
    ! create from datetime string
    date5 = datetime("2023-05-08 12:32:30")
    day2 = puredate("2023-05-08")
    time1 = puretime("12:32:30")
    call test%assert_true(date5 == time1%with_date(day2))
    call test%assert_true(date5 == day2%with_time(time1))
    call test%assert_true(date5 == datetime(day2, time1))

    ! use cf-convention string and value
    date5 = datetime("seconds since 1992-10-8 15:15:42", day_seconds - hour_seconds)
    call test%assert_true(date5%str() == "1992-10-09 14:15:42")
    date5 = datetime("minutes since 1992-10-8 15:15:42", DAY_MINUTES - HOUR_MINUTES)
    call test%assert_true(date5%str() == "1992-10-09 14:15:42")
    date5 = datetime("hours since 1992-10-8 15:15:42", DAY_HOURS - 1)
    call test%assert_true(date5%str() == "1992-10-09 14:15:42")
    date5 = datetime("days since 1992-10-8 15:15:42", 1)
    call test%assert_true(date5%str() == "1992-10-09 15:15:42")

    ! test now, today, currently
    day1 = today()
    time1 = currently()
    date1 = now()
    date3 = date2%replace(year=day1%year, month=day1%month, day=day1%day, hour=time1%hour, minute=time1%minute, second=time1%second)
    ! "today" + "currently" was called before "now"
    call test%assert_true(date3 <= date1)

    ! copy dt from date, compare dt and date
    date2 = day1
    call test%assert_true(date2 <= date3)
    call test%assert_true(date2 == day1)
    call test%assert_true(day1 == date2)
    call test%assert_false(date2 /= day1)
    call test%assert_false(day1 /= date2)
    call test%assert_true(date3 < day1 + one_day())
    call test%assert_true(day1 + one_day() > date3)
    call test%assert_true(date3 <= day1 + one_day())
    call test%assert_true(day1 + one_day() >= date3)
    call test%assert_true(date3 + one_day() > day1)
    call test%assert_true(day1 < date3 + one_day())
    call test%assert_true(date3 + one_day() >= day1)
    call test%assert_true(day1 <= date3 + one_day())
    call test%assert_true(date3 - day1 >= zero_delta())
    call test%assert_true(day1 <= day1 + one_day())
    call test%assert_true(day1 + one_day() >= day1)

    ! date replace
    call test%assert_true(day1%replace(day1%year+1, day=1) > day1)

    ! date manipulation
    day2 = 731 * one_day() + day1
    call test%assert_greater_equal(day2%year, day1%year+2_i4)
    call test%assert_true(day2-day1 == 731*one_day())
    call test%assert_true(day2-day1%with_time() == 731*one_day())

    day2 = day1 - 731 * one_day()
    call test%assert_less_equal(day2%year, day1%year-2_i4)

    ! try operations
    delta = -one_day()
    call test%assert_true(delta < zero_delta())
    delta = +one_day()
    call test%assert_true(delta > zero_delta())
    delta = one_day() + 1*one_hour()
    call test%assert_true(delta > one_day())
    delta = 1*one_day() + one_hour()
    call test%assert_true(delta > one_day())
    delta = one_hour() - one_day()
    call test%assert_true(delta < zero_delta())
    delta = 1*one_hour() - one_day()
    call test%assert_true(delta < zero_delta())
    call test%assert_true(one_minute() == minute_seconds * one_second())

    ! time arithmetics
    call test%assert_true(day_hour(23) + 2*one_hour() == day_hour(1))
    call test%assert_true(2*one_hour() + day_hour(23) == day_hour(1))
    call test%assert_true(day_hour(0) - one_hour() == day_hour(23))
    call test%assert_true(midday() + one_day() == midday())
    call test%assert_true(midday() - one_day() == midday())
    delta = one_day() + one_hour()
    call test%assert_true(midday() + delta == day_hour(13))
    call test%assert_true(midday() - delta == day_hour(11))
    delta = one_hour() - 2*one_day()
    call test%assert_true(midday() + delta == day_hour(13))
    call test%assert_true(midday() - delta == day_hour(11))
    call test%assert_true(midday() - midnight() == 12*one_hour())
    call test%assert_true(midnight() - midday() == -12*one_hour())

    ! interaction with julian
    date1 = now()
    julian = date1%julian(calendar=1)
    day1 = puredate(julian, calendar=1)
    julian2 = day1%julian(calendar=1)
    date2 = datetime(julian, calendar=1)
    ! conversion should not alter the date
    call test%assert_true(date1 == date2)
    ! date and date from datetime need to match
    call test%assert_true(day1 == date2%date())
    ! date with time has higher julian day fraction
    call test%assert_greater_equal(julian, julian2)

    ! partial datetime init from string
    call test%assert_true(datetime("1992-10-8 15:15:42") == datetime("1992-10-08T15:15:42"))
    call test%assert_true(datetime("1992-10-08 15:15:00") == datetime("1992-10-08 15:15"))
    call test%assert_true(datetime("1992-10-08 15:00:00") == datetime("1992-10-08 15"))
    call test%assert_true(datetime("1992-10-08T00:00:00") == datetime("1992-10-08"))
    call test%assert_true(datetime("1992-10-01T00:00:00") == datetime("1992-10"))
    call test%assert_true(datetime("1992-01-01T00:00:00") == datetime("1992"))
    call test%assert_true(datetime("1992-10-01 15:15:00") == datetime("1992-10T15:15"))
    call test%assert_true(datetime("1992-01-01 15:15:00") == datetime("1992 15:15"))

    ! next new dates
    date1 = datetime("2024-12-07 12:32:30")
    date2 = datetime("2024-11-07 12:32:30")
    day1 = date1%date()
    day2 = date2%date()
    time1 = date1%time()

    call test%assert_true(date1%next_new_year() == datetime(2025))
    call test%assert_true(date1%next_new_month() == datetime(2025))
    call test%assert_true(date2%next_new_month() == datetime(2024, 12))
    call test%assert_true(date1%next_new_day() == datetime(2024, 12, 8))
    call test%assert_true(date1%next_new_week() == datetime(2024, 12, 9))
    call test%assert_true(date1%next_new_hour() == datetime(2024, 12, 7, 13))
    call test%assert_true(date1%next_new_minute() == datetime(2024, 12, 7, 12, 33))

    call test%assert_true(day1%next_new_year() == puredate(2025))
    call test%assert_true(day1%next_new_month() == puredate(2025))
    call test%assert_true(day2%next_new_month() == puredate(2024, 12))
    call test%assert_true(day1%next_new_day() == puredate(2024, 12, 8))
    call test%assert_true(day1%next_new_week() == puredate(2024, 12, 9))

    call test%assert_true(time1%next_new_hour() == puretime(13, 0))
    call test%assert_true(time1%next_new_minute() == puretime(12, 33))

  end subroutine test_datetime_types

end program test_mo_datetime
