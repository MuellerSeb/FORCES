program test_mo_timeseries
  use mo_unittest, only: test_case, test_suite
  use mo_datetime, only: datetime
  use mo_kind, only: i4, dp
  use mo_timeseries, only: time_t, resampler_t, daily, hourly, monthly, yearly, varying, end_timestamp, &
                           instant_timestamp, ts_instant, ts_interval, ts_none, ts_mean, ts_sum, ts_previous, &
                           ts_nearest, ts_linear

  implicit none

  type(test_suite) :: suite
  call suite%run('time_axis_contiguous', test_time_axis_contiguous)
  call suite%run('time_axis_discrete', test_time_axis_discrete)
  call suite%run('time_axis_cf_roundtrip', test_time_axis_cf_roundtrip)
  call suite%run('time_axis_cf_timestep_inference', test_time_axis_cf_timestep_inference)
  call suite%run('time_window_indices', test_time_window_indices)
  call suite%run('time_interval_resample', test_time_interval_resample)
  call suite%run('time_instant_resample', test_time_instant_resample)
  call suite%run('resampler_destroy', test_resampler_destroy)
  call suite%finish()

contains

  !> \brief Check contiguous time axes and interval bounds.
  subroutine test_time_axis_contiguous(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: daily_axis, hourly_axis
    type(datetime) :: expected, actual

    call daily_axis%init(datetime("1990-01-01"), datetime("1990-01-04"), timestep=daily)

    call test%assert_equal(daily_axis%n_times(), 3_i4)
    if (daily_axis%n_times() /= 3_i4) return
    call test%assert_equal(daily_axis%values, [1_i4, 2_i4, 3_i4])
    call test%assert_true(daily_axis%has_bounds(), "daily_axis has bounds")
    if (.not. daily_axis%has_bounds()) return
    call test%assert_equal(shape(daily_axis%bounds), [2, 3], "daily_axis bounds shape")
    if (any(shape(daily_axis%bounds) /= [2, 3])) return
    call test%assert_equal((daily_axis%bounds(1, :)), [0_i4, 1_i4, 2_i4])
    call test%assert_equal((daily_axis%bounds(2, :)), [1_i4, 2_i4, 3_i4])
    call test%assert_equal(daily_axis%timestep, daily)
    call test%assert_equal(daily_axis%timestamp, end_timestamp)
    expected = datetime("1990-01-01")
    actual = daily_axis%lower(1_i4)
    call test%assert_equal(actual%str(), expected%str())
    expected = datetime("1990-01-02")
    actual = daily_axis%time(1_i4)
    call test%assert_equal(actual%str(), expected%str())

    call hourly_axis%init(datetime("1992-02-01"), datetime("1992-02-01 03:00:00"), timestep=hourly)

    call test%assert_equal(hourly_axis%n_times(), 3_i4)
    if (hourly_axis%n_times() /= 3_i4) return
    call test%assert_equal(hourly_axis%values, [1_i4, 2_i4, 3_i4])
    call test%assert_true(hourly_axis%has_bounds(), "hourly_axis has bounds")
    if (.not. hourly_axis%has_bounds()) return
    call test%assert_equal(shape(hourly_axis%bounds), [2, 3], "hourly_axis bounds shape")
    if (any(shape(hourly_axis%bounds) /= [2, 3])) return
    call test%assert_equal((hourly_axis%bounds(1, :)), [0_i4, 1_i4, 2_i4])
    call test%assert_equal((hourly_axis%bounds(2, :)), [1_i4, 2_i4, 3_i4])
    expected = datetime("1992-02-01 03:00:00")
    actual = hourly_axis%upper(3_i4)
    call test%assert_equal(actual%str(), expected%str())
  end subroutine test_time_axis_contiguous

  !> \brief Check discrete time axes and copying.
  subroutine test_time_axis_discrete(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: axis, copy

    call axis%init_discrete(datetime("1990-01-01"), datetime("1990-01-02"), timestep=hourly)
    call axis%copy_to(copy)

    call test%assert_equal(axis%n_times(), 24_i4)
    if (axis%n_times() /= 24_i4) return
    call test%assert_equal(axis%values(1_i4), 0_i4)
    call test%assert_equal(axis%values(24_i4), 23_i4)
    call test%assert_equal(axis%timestamp, instant_timestamp)
    call test%assert_false(axis%has_bounds())
    call test%assert_true(allocated(copy%values), "copied time coordinates")
    if (.not. allocated(copy%values)) return
    call test%assert_equal(copy%values, axis%values)
    call test%assert_equal(copy%timestamp, instant_timestamp)
    call test%assert_false(copy%has_bounds())

    call axis%init_discrete(datetime("1990-01-01"), datetime("1990-01-02"), timestep=daily, include_end=.true.)

    call test%assert_equal(axis%n_times(), 2_i4)
    if (.not. allocated(axis%values)) return
    call test%assert_equal(axis%values, [0_i4, 1_i4])
    call test%assert_false(axis%has_bounds())
  end subroutine test_time_axis_discrete

  !> \brief Check round trips of CF time coordinates and bounds.
  subroutine test_time_axis_cf_roundtrip(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: axis, copy
    integer(i4), allocatable :: values(:), bounds(:, :)
    character(:), allocatable :: units
    integer(i4) :: in_values(2), in_bounds(2, 2)

    in_values = [24_i4, 48_i4]
    in_bounds(:, 1_i4) = [0_i4, 24_i4]
    in_bounds(:, 2_i4) = [24_i4, 48_i4]

    call axis%init_cf(in_values, "hours since 2000-01-01 00:00:00", bounds=in_bounds)
    call axis%copy_to(copy)
    call axis%to_cf(values, bounds, units)

    call test%assert_true(allocated(values), "exported CF time coordinates")
    if (allocated(values)) call test%assert_equal(values, in_values)
    call test%assert_true(allocated(bounds), "exported CF bounds")
    if (allocated(bounds)) call test%assert_equal(bounds, in_bounds)
    call test%assert_true(allocated(units), "exported CF time units")
    if (allocated(units)) call test%assert_equal(trim(units), "hours since 2000-01-01 00:00:00")
    call test%assert_equal(axis%timestep, daily)
    call test%assert_true(allocated(copy%values), "copied CF time coordinates")
    if (allocated(copy%values)) call test%assert_equal(copy%values, in_values)
    call test%assert_true(copy%has_bounds())
    if (copy%has_bounds()) call test%assert_equal(copy%bounds, in_bounds)

    call axis%init_cf(in_values, "hours since 2000-01-01 00:00:00")
    call axis%to_cf(values, bounds, units)

    call test%assert_true(allocated(values), "exported CF time coordinates")
    if (allocated(values)) call test%assert_equal(values, in_values)
    call test%assert_false(allocated(bounds))
    call test%assert_equal(axis%timestamp, instant_timestamp)
    call test%assert_false(axis%has_bounds())

    call axis%init_cf(in_values, "hours since 2000-01-01 00:00:00", timestamp=end_timestamp, infer_bounds=.true.)
    call test%assert_true(axis%has_bounds())
    if (axis%has_bounds()) call test%assert_equal(axis%bounds, in_bounds)

    call axis%init_cf(in_values, "hours since 2000-01-01 00:00:00", bounds=in_bounds, infer_bounds=.true.)
    call test%assert_true(axis%has_bounds())
    if (axis%has_bounds()) call test%assert_equal(axis%bounds, in_bounds)
  end subroutine test_time_axis_cf_roundtrip

  !> \brief Check timestep inference from CF coordinates.
  subroutine test_time_axis_cf_timestep_inference(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: axis
    integer(i4) :: values(2), bounds(2, 2)

    call axis%init_cf([31_i4], "days since 2000-01-01 00:00:00", bounds=reshape([0_i4, 31_i4], [2_i4, 1_i4]))
    call test%assert_equal(axis%timestep, monthly, "single calendar month")

    call axis%init_cf([366_i4], "days since 2000-01-01 00:00:00", bounds=reshape([0_i4, 366_i4], [2_i4, 1_i4]))
    call test%assert_equal(axis%timestep, yearly, "single calendar year")

    values = [212_i4, 243_i4]
    bounds = reshape([181_i4, 212_i4, 212_i4, 243_i4], [2_i4, 2_i4])
    call axis%init_cf(values, "days since 2001-01-01 00:00:00", bounds=bounds)
    call test%assert_equal(axis%timestep, monthly, "equal-duration calendar months")

    call axis%init_cf([32_i4], "days since 2000-01-01 00:00:00", bounds=reshape([1_i4, 32_i4], [2_i4, 1_i4]))
    call test%assert_equal(axis%timestep, 744_i4, "non-calendar 31-day interval")

    call axis%init_cf([91_i4], "days since 2000-01-01 00:00:00", bounds=reshape([0_i4, 91_i4], [2_i4, 1_i4]))
    call test%assert_equal(axis%timestep, varying, "multi-month interval")

    call axis%init_cf([731_i4], "days since 2000-01-01 00:00:00", bounds=reshape([0_i4, 731_i4], [2_i4, 1_i4]))
    call test%assert_equal(axis%timestep, varying, "multi-year interval")

    call axis%init_cf([31_i4], "days since 2000-01-01 00:00:00")
    call test%assert_equal(axis%timestep, varying, "single unbounded entry")
  end subroutine test_time_axis_cf_timestep_inference

  !> \brief Check indices for a selected time window.
  subroutine test_time_window_indices(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: axis
    integer(i4) :: first, last

    call axis%init(datetime("1990-01-01"), datetime("1990-01-05"), timestep=daily)
    call axis%window_indices(datetime("1990-01-02"), datetime("1990-01-04"), first, last)

    call test%assert_equal(first, 2_i4)
    call test%assert_equal(last, 3_i4)
    call test%assert_greater_equal(axis%n_times(), 3_i4, "axis contains the selected window")
    if (test%failed()) return
    call test%assert_equal(axis%values(first:last), [2_i4, 3_i4])
  end subroutine test_time_window_indices

  !> \brief Check resampling of interval values.
  subroutine test_time_interval_resample(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: hourly_axis, daily_axis, derived_hourly_axis, window_hourly_axis
    type(time_t) :: start_default_axis, end_default_axis
    type(time_t) :: long_daily_axis, long_hourly_axis
    type(resampler_t) :: resampler
    real(dp) :: hourly_values(48), daily_values(2)
    real(dp) :: daily_result(2), hourly_result(48)
    real(dp) :: hourly_matrix(2, 48), daily_matrix(2, 2)
    real(dp) :: hourly_series(48, 2), daily_series(2, 2), hourly_series_result(48, 2), daily_series_result(2, 2)
    integer(i4) :: i

    hourly_values(1_i4:24_i4) = 1.0_dp
    hourly_values(25_i4:48_i4) = 3.0_dp
    daily_values = [10.0_dp, 20.0_dp]

    call hourly_axis%init(datetime("1990-01-01"), datetime("1990-01-03"), timestep=hourly)
    call daily_axis%init(datetime("1990-01-01"), datetime("1990-01-03"), timestep=daily)
    derived_hourly_axis = daily_axis%resampled(timestep=hourly)
    call test%assert_true(allocated(derived_hourly_axis%values), "resampled time coordinates")
    if (.not. allocated(derived_hourly_axis%values)) return
    call test%assert_true(allocated(hourly_axis%values), "hourly time coordinates")
    if (.not. allocated(hourly_axis%values)) return
    call test%assert_equal(derived_hourly_axis%values, hourly_axis%values)
    call test%assert_true(allocated(derived_hourly_axis%bounds), "resampled time bounds")
    if (.not. allocated(derived_hourly_axis%bounds)) return
    call test%assert_true(allocated(hourly_axis%bounds), "hourly time bounds")
    if (.not. allocated(hourly_axis%bounds)) return
    call test%assert_equal(derived_hourly_axis%bounds, hourly_axis%bounds)
    window_hourly_axis = daily_axis%resampled(timestep=hourly, timeframe_start=datetime("1990-01-02"), &
                                              timeframe_end=datetime("1990-01-03"))
    call test%assert_equal(window_hourly_axis%n_times(), 24_i4)
    if (.not. allocated(window_hourly_axis%values)) return
    call test%assert_equal(window_hourly_axis%values, [(i, i=25_i4, 48_i4)])
    start_default_axis = daily_axis%resampled(timestep=hourly, timeframe_end=datetime("1990-01-02"))
    call test%assert_true(allocated(start_default_axis%values), "coordinates with default start")
    if (allocated(start_default_axis%values)) call test%assert_equal(start_default_axis%values, [(i, i=1_i4, 24_i4)])
    end_default_axis = daily_axis%resampled(timestep=hourly, timeframe_start=datetime("1990-01-02"))
    call test%assert_true(allocated(end_default_axis%values), "coordinates with default end")
    if (allocated(end_default_axis%values)) call test%assert_equal(end_default_axis%values, [(i, i=25_i4, 48_i4)])

    call resampler%init(hourly_axis, daily_axis, support=ts_interval, method=ts_mean)
    call resampler%execute(hourly_values, daily_result)
    call test%assert_close(daily_result, [1.0_dp, 3.0_dp], 1.0e-12_dp)

    call resampler%init(hourly_axis, daily_axis, support=ts_interval, method=ts_sum)
    call resampler%execute([(1.0_dp, i=1_i4, 48_i4)], daily_result)
    call test%assert_close(daily_result, [24.0_dp, 24.0_dp], 1.0e-12_dp)

    call resampler%init(daily_axis, hourly_axis, support=ts_interval, method=ts_mean)
    call resampler%execute(daily_values, hourly_result)
    call test%assert_close(hourly_result(1_i4:24_i4), [(10.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)
    call test%assert_close(hourly_result(25_i4:48_i4), [(20.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)

    call resampler%init(daily_axis, hourly_axis, support=ts_interval, method=ts_sum)
    call resampler%execute([24.0_dp, 48.0_dp], hourly_result)
    call test%assert_close(hourly_result(1_i4:24_i4), [(1.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)
    call test%assert_close(hourly_result(25_i4:48_i4), [(2.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)

    hourly_matrix(1_i4, :) = hourly_values
    hourly_matrix(2_i4, :) = 2.0_dp * hourly_values
    call resampler%init(hourly_axis, daily_axis, support=ts_interval, method=ts_mean)
    call resampler%execute(hourly_matrix, daily_matrix)
    call test%assert_close((daily_matrix(1_i4, :)), [1.0_dp, 3.0_dp], 1.0e-12_dp)
    call test%assert_close((daily_matrix(2_i4, :)), [2.0_dp, 6.0_dp], 1.0e-12_dp)

    daily_series(:, 1_i4) = daily_values
    daily_series(:, 2_i4) = 2.0_dp * daily_values
    call resampler%init(daily_axis, hourly_axis, support=ts_interval, method=ts_mean)
    call resampler%execute_series(daily_series, hourly_series_result)
    call test%assert_close(hourly_series_result(1_i4:24_i4, 1_i4), [(10.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)
    call test%assert_close(hourly_series_result(25_i4:48_i4, 1_i4), [(20.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)
    call test%assert_close(hourly_series_result(1_i4:24_i4, 2_i4), [(20.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)
    call test%assert_close(hourly_series_result(25_i4:48_i4, 2_i4), [(40.0_dp, i=1_i4, 24_i4)], 1.0e-12_dp)

    hourly_series(:, 1_i4) = 1.0_dp
    hourly_series(:, 2_i4) = 2.0_dp
    call resampler%init(hourly_axis, daily_axis, support=ts_interval, method=ts_sum)
    call resampler%execute_series(hourly_series, daily_series_result)
    call test%assert_close(daily_series_result(:, 1_i4), [24.0_dp, 24.0_dp], 1.0e-12_dp)
    call test%assert_close(daily_series_result(:, 2_i4), [48.0_dp, 48.0_dp], 1.0e-12_dp)

    call long_daily_axis%init(datetime("1990-01-01"), datetime("2020-01-01"), timestep=daily)
    long_hourly_axis = long_daily_axis%resampled(timestep=hourly)
    call test%assert_equal(long_hourly_axis%n_times(), 24_i4 * long_daily_axis%n_times())
    call resampler%init(long_daily_axis, long_hourly_axis, support=ts_interval, method=ts_mean)
  end subroutine test_time_interval_resample

  !> \brief Check resampling of instantaneous values.
  subroutine test_time_instant_resample(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: source_axis, target_axis
    type(resampler_t) :: resampler
    real(dp) :: source(3), target(3)
    real(dp) :: source_series(3, 2), target_series(3, 2)

    source = [0.0_dp, 10.0_dp, 20.0_dp]
    call source_axis%init_cf([0_i4, 10_i4, 20_i4], "hours since 2000-01-01 00:00:00")
    call target_axis%init_cf([5_i4, 15_i4, 20_i4], "hours since 2000-01-01 00:00:00")
    call test%assert_false(source_axis%has_bounds())
    call test%assert_false(target_axis%has_bounds())

    call resampler%init(source_axis, target_axis, support=ts_instant, method=ts_none, interpolation=ts_previous)
    call resampler%execute(source, target)
    call test%assert_close(target, [0.0_dp, 10.0_dp, 20.0_dp], 1.0e-12_dp)

    call resampler%init(source_axis, target_axis, support=ts_instant, method=ts_none, interpolation=ts_nearest)
    call resampler%execute(source, target)
    call test%assert_close(target, [0.0_dp, 10.0_dp, 20.0_dp], 1.0e-12_dp)

    call resampler%init(source_axis, target_axis, support=ts_instant, method=ts_none, interpolation=ts_linear)
    call resampler%execute(source, target)
    call test%assert_close(target, [5.0_dp, 15.0_dp, 20.0_dp], 1.0e-12_dp)

    source_series(:, 1_i4) = source
    source_series(:, 2_i4) = 2.0_dp * source
    call resampler%execute_series(source_series, target_series)
    call test%assert_close(target_series(:, 1_i4), [5.0_dp, 15.0_dp, 20.0_dp], 1.0e-12_dp)
    call test%assert_close(target_series(:, 2_i4), [10.0_dp, 30.0_dp, 40.0_dp], 1.0e-12_dp)

    call resampler%init(source_axis, target_axis, support=ts_instant, method=ts_none, interpolation=ts_previous)
    call resampler%execute_series(source_series, target_series)
    call test%assert_close(target_series(:, 1_i4), [0.0_dp, 10.0_dp, 20.0_dp], 1.0e-12_dp)
    call test%assert_close(target_series(:, 2_i4), [0.0_dp, 20.0_dp, 40.0_dp], 1.0e-12_dp)

    call resampler%init(source_axis, target_axis, support=ts_instant, method=ts_none, interpolation=ts_nearest)
    call resampler%execute_series(source_series, target_series)
    call test%assert_close(target_series(:, 1_i4), [0.0_dp, 10.0_dp, 20.0_dp], 1.0e-12_dp)
    call test%assert_close(target_series(:, 2_i4), [0.0_dp, 20.0_dp, 40.0_dp], 1.0e-12_dp)
  end subroutine test_time_instant_resample

  !> \brief Check resampler reuse and cleanup.
  subroutine test_resampler_destroy(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: instant_source, instant_target, interval_axis
    type(resampler_t) :: resampler
    real(dp) :: result(2)

    call resampler%destroy()
    call resampler%destroy()
    call test%assert_false(allocated(resampler%source%values))
    call test%assert_false(allocated(resampler%target%values))

    call instant_source%init_cf([0_i4, 1_i4], "days since 2000-01-01")
    call instant_target%init_cf([0_i4, 1_i4], "days since 2000-01-01")
    call interval_axis%init(datetime("2000-01-01"), datetime("2000-01-03"), timestep=daily)

    resampler%omp_min = 3_i4
    call resampler%init(instant_source, instant_target, support=ts_instant, method=ts_none)
    call test%assert_equal(resampler%omp_min, 3_i4)
    call test%assert_true(allocated(resampler%left))
    call test%assert_false(allocated(resampler%source_bounds))
    call resampler%init(interval_axis, interval_axis, support=ts_interval, method=ts_mean)
    call test%assert_false(allocated(resampler%left))
    call test%assert_false(allocated(resampler%weight))
    call test%assert_false(allocated(resampler%source_values))
    call test%assert_false(allocated(resampler%target_values))
    call test%assert_true(allocated(resampler%first))
    call resampler%execute([2.0_dp, 4.0_dp], result)
    call test%assert_close(result, [2.0_dp, 4.0_dp], 0.0_dp)

    call resampler%init(instant_source, instant_target, support=ts_instant, method=ts_none)
    call test%assert_false(allocated(resampler%first))
    call test%assert_false(allocated(resampler%last))
    call test%assert_false(allocated(resampler%source_bounds))
    call test%assert_false(allocated(resampler%target_bounds))
    call resampler%execute([3.0_dp, 5.0_dp], result)
    call test%assert_close(result, [3.0_dp, 5.0_dp], 0.0_dp)

    call resampler%destroy()
    call resampler%destroy()
    call test%assert_false(allocated(resampler%source%values))
    call test%assert_false(allocated(resampler%target%values))
    call test%assert_false(allocated(resampler%source%units))
    call test%assert_false(allocated(resampler%target%units))
    call test%assert_false(allocated(resampler%left))
    call test%assert_false(allocated(resampler%weight))
    call test%assert_equal(resampler%omp_min, 1024_i4)
    call test%assert_equal(instant_source%n_times(), 2_i4)
    call test%assert_equal(interval_axis%n_times(), 2_i4)
  end subroutine test_resampler_destroy

end program test_mo_timeseries
