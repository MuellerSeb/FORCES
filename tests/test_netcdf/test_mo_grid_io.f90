program test_mo_grid_io
  use mo_unittest, only: test_case, test_suite
  implicit none

  type(test_suite) :: suite
  call suite%run('output', test_output)
  call suite%run('output_cache', test_output_cache)
  call suite%run('output_cache_static_contiguous', test_output_cache_static_contiguous)
  call suite%run('single_month_input', test_single_month_input)
  call suite%run('cf_packing_roundtrip', test_cf_packing_roundtrip)
  call suite%finish()

contains

  !> \brief Read back the output of a gridded simulation.
  subroutine test_output(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    call run_output_case(test, "height.nc")
  end subroutine test_output

  !> \brief Read back gridded output written with a cache.
  subroutine test_output_cache(test)
    use mo_kind, only: i4
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    call run_output_case(test, "height_cache.nc", cache_size=16_i4)
  end subroutine test_output_cache

  !> \brief Read back cached gridded output with contiguous static variables.
  subroutine test_output_cache_static_contiguous(test)
    use mo_kind, only: i4
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    call run_output_case(test, "height_cache_static.nc", cache_size=16_i4, static_contiguous=.true.)
  end subroutine test_output_cache_static_contiguous

  !> \brief Infer monthly input cadence from a single bounded interval.
  subroutine test_single_month_input(test)
    use mo_grid, only: grid_t
    use mo_grid_io, only: add_var, var, output_dataset, input_dataset, monthly
    use mo_datetime, only: datetime
    use mo_kind, only: dp, i4
    use mo_timeseries, only: time_t
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(output_dataset) :: out_ds
    type(input_dataset) :: in_ds
    type(time_t) :: axis
    type(var), allocatable :: vars(:)
    real(dp), allocatable :: height(:)

    call grid%from_ascii_file("./files/dem.asc")
    allocate(height(grid%ncells), source=1.0_dp)
    allocate(vars(0))
    call add_var(vars, var(name="height", units="m", static=.false.))

    call out_ds%init("single_month.nc", grid=grid, vars=vars, start_time=datetime("2000-01-01"), delta="days")
    call out_ds%update("height", height)
    call out_ds%write(datetime("2000-02-01"))
    call out_ds%close()

    call in_ds%init("single_month.nc", grid=grid, vars=vars)
    axis = in_ds%time_axis()
    call test%assert_equal(in_ds%timestep, monthly, "single bounded input month")
    call test%assert_equal(axis%timestep, monthly, "single bounded time axis month")
    call test%assert_true(allocated(axis%bounds), "single bounded time axis has bounds")
    if (allocated(axis%bounds)) then
      call test%assert_equal(axis%bounds, reshape([0_i4, 31_i4], [2, 1]), "single bounded time axis bounds")
    end if
    call in_ds%close()
  end subroutine test_single_month_input

  !> \brief Check CF packed data and typed reads of static, temporal, and layered fields.
  subroutine test_cf_packing_roundtrip(test)
    use mo_datetime, only: datetime
    use mo_grid, only: grid_t
    use mo_grid_io, only: add_var, var, output_dataset, input_dataset
    use mo_kind, only: dp, i1, i2, i4, i8, sp
    use mo_netcdf, only: NcDataset, NcVariable
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(output_dataset) :: out_ds
    type(input_dataset) :: in_ds
    type(NcDataset) :: nc
    type(NcVariable) :: nc_var
    type(var), allocatable :: vars(:)
    type(var) :: meta
    real(dp), allocatable :: static_values(:), static_read(:), temporal_read(:), temporal_chunk(:, :)
    real(dp), allocatable :: layered_values(:, :), layered_read(:, :), layered_chunk(:, :, :)
    real(sp), allocatable :: static_read_sp(:), temporal_values(:)
    integer(i1), allocatable :: static_read_i1(:)
    integer(i2), allocatable :: raw(:, :)
    integer(i2), allocatable :: static_read_i2(:)
    integer(i4), allocatable :: static_read_i4(:), temporal_read_i4(:), temporal_chunk_i4(:, :)
    integer(i4), allocatable :: layered_read_i4(:, :), layered_chunk_i4(:, :, :)
    integer(i8), allocatable :: static_read_i8(:)

    call grid%from_ascii_file("./files/dem.asc")
    allocate(static_values(grid%ncells), source=11.0_dp)
    allocate(temporal_values(grid%ncells), source=2.0_sp)
    allocate(vars(0))
    call add_var(vars, var(name="packed_static", static=.true., allow_static=.true., dtype="i16", kind="dp", &
                           scale_dtype="f32", scale_factor=0.5_dp, add_offset=10.0_dp))
    call add_var(vars, var(name="packed_temporal", dtype="i16", kind="sp", scale_dtype="f64", &
                           scale_factor=0.25_dp))
    call add_var(vars, var(name="packed_layered", dtype="i16", kind="dp", scale_dtype="f64", layered=.true., &
                           scale_factor=0.5_dp, add_offset=0.0_dp))
    allocate(layered_values(grid%ncells, 2_i4))
    layered_values(:, 1) = 5.0_dp
    layered_values(:, 2) = 6.0_dp

    call out_ds%init("grid_cf_packing.nc", grid=grid, vars=vars, start_time=datetime("2000-01-01"), delta="days", &
                     layer=[1.0_dp, 2.0_dp], layer_vertices=[0.5_dp, 1.5_dp, 2.5_dp])
    call out_ds%update("packed_static", static_values)
    call out_ds%write_static()
    call out_ds%update("packed_temporal", temporal_values)
    call out_ds%update_layered("packed_layered", layered_values)
    call out_ds%write(datetime("2000-01-02"))
    temporal_values = 2.25_sp
    layered_values = layered_values + 0.5_dp
    call out_ds%update("packed_temporal", temporal_values)
    call out_ds%update_layered("packed_layered", layered_values)
    call out_ds%write(datetime("2000-01-03"))
    call out_ds%close()

    nc = NcDataset("grid_cf_packing.nc", "r")
    nc_var = nc%getVariable("packed_static")
    call test%assert_equal(trim(nc_var%getAttributeDtype("scale_factor")), "f32")
    call nc_var%getData(raw)
    call test%assert_true(allocated(raw), "raw packed grid values allocated")
    if (allocated(raw)) call test%assert_all(raw == 2_i2 .or. raw == -9999_i2, "packed codes and fill")
    nc_var = nc%getVariable("packed_temporal")
    call test%assert_equal(trim(nc_var%getAttributeDtype("scale_factor")), "f64")
    call test%assert_false(nc_var%hasAttribute("add_offset"), "grid factor-only output omits add_offset")
    call nc%close()

    call in_ds%init("grid_cf_packing.nc", grid=grid, vars=vars)
    meta = in_ds%meta("packed_static")
    call test%assert_equal(trim(meta%dtype), "i16")
    call test%assert_equal(trim(meta%kind), "dp")
    call test%assert_equal(trim(meta%scale_dtype), "f32")
    allocate(static_read(grid%ncells), static_read_sp(grid%ncells), temporal_read(grid%ncells))
    allocate(layered_read(grid%ncells, 2_i4))
    allocate(static_read_i1(grid%ncells), static_read_i2(grid%ncells), static_read_i4(grid%ncells), &
             static_read_i8(grid%ncells), temporal_read_i4(grid%ncells), layered_read_i4(grid%ncells, 2_i4))
    call in_ds%read("packed_static", static_read)
    call in_ds%read("packed_static", static_read_sp)
    call in_ds%read("packed_static", static_read_i1)
    call in_ds%read("packed_static", static_read_i2)
    call in_ds%read("packed_static", static_read_i4)
    call in_ds%read("packed_static", static_read_i8)
    call in_ds%read("packed_temporal", temporal_read, current_time=datetime("2000-01-03"))
    call in_ds%read("packed_temporal", temporal_read_i4, current_time=datetime("2000-01-03"))
    call in_ds%read_layered("packed_layered", layered_read, current_time=datetime("2000-01-03"))
    call in_ds%read_layered("packed_layered", layered_read_i4, current_time=datetime("2000-01-03"))
    call in_ds%read_chunk("packed_temporal", temporal_chunk, &
                          timeframe_start=datetime("2000-01-01"), timeframe_end=datetime("2000-01-03"))
    call in_ds%read_chunk("packed_temporal", temporal_chunk_i4, &
                          timeframe_start=datetime("2000-01-01"), timeframe_end=datetime("2000-01-03"))
    call in_ds%read_chunk_layered("packed_layered", layered_chunk, &
                                  timeframe_start=datetime("2000-01-01"), timeframe_end=datetime("2000-01-03"))
    call in_ds%read_chunk_layered("packed_layered", layered_chunk_i4, &
                                  timeframe_start=datetime("2000-01-01"), timeframe_end=datetime("2000-01-03"))
    call in_ds%close()
    call test%assert_close(static_read, static_values, 1.0e-12_dp)
    call test%assert_close(static_read_sp, real(static_values, sp), 1.0e-6_sp)
    call test%assert_equal(static_read_i1, 11_i1, "packed static read into i1")
    call test%assert_equal(static_read_i2, 11_i2, "packed static read into i2")
    call test%assert_equal(static_read_i4, 11_i4, "packed static read into i4")
    call test%assert_equal(static_read_i8, 11_i8, "packed static read into i8")
    call test%assert_close(temporal_read, real(temporal_values, dp), 1.0e-12_dp)
    call test%assert_equal(temporal_read_i4, 2_i4, "packed real values truncate toward zero into integers")
    call test%assert_close(layered_read, layered_values, 1.0e-12_dp)
    call test%assert_equal(layered_read_i4(:, 1), 5_i4, "packed layered first layer into integers")
    call test%assert_equal(layered_read_i4(:, 2), 6_i4, "packed layered second layer into integers")
    call test%assert_true(allocated(temporal_chunk), "temporal chunk allocated")
    if (allocated(temporal_chunk)) then
      call test%assert_equal(shape(temporal_chunk), [int(grid%ncells, i4), 2_i4])
      if (size(temporal_chunk, 2) == 2) then
        call test%assert_less(abs(temporal_chunk(:, 1) - 2.0_dp), 1.0e-12_dp, "first temporal record")
        call test%assert_less(abs(temporal_chunk(:, 2) - 2.25_dp), 1.0e-12_dp, "second temporal record")
      end if
    end if
    call test%assert_true(allocated(temporal_chunk_i4), "integer temporal chunk allocated")
    if (allocated(temporal_chunk_i4)) then
      call test%assert_equal(temporal_chunk_i4, 2_i4, "packed chunk read into integers")
    end if
    call test%assert_true(allocated(layered_chunk), "layered chunk allocated")
    if (allocated(layered_chunk)) then
      call test%assert_equal(shape(layered_chunk), [int(grid%ncells, i4), 2_i4, 2_i4])
      if (all(shape(layered_chunk) == [int(grid%ncells, i4), 2_i4, 2_i4])) then
        call test%assert_less(abs(layered_chunk(:, :, 2) - layered_values), 1.0e-12_dp, "second layered record")
      end if
    end if
    call test%assert_true(allocated(layered_chunk_i4), "integer layered chunk allocated")
    if (allocated(layered_chunk_i4)) then
      call test%assert_equal(shape(layered_chunk_i4), [int(grid%ncells, i4), 2_i4, 2_i4])
      if (size(layered_chunk_i4, 2) == 2) then
        call test%assert_equal((layered_chunk_i4(:, 1, :)), 5_i4, "packed layered first-layer chunk into integers")
        call test%assert_equal((layered_chunk_i4(:, 2, :)), 6_i4, "packed layered second-layer chunk into integers")
      end if
    end if
  end subroutine test_cf_packing_roundtrip

  !> \brief Write and read a gridded simulation using the selected cache layout.
  subroutine run_output_case(test, outfile, cache_size, static_contiguous)
    use mo_kind, only: dp, i4, sp, i8
    use mo_grid, only: grid_t
    use mo_grid_io, only: add_var, var, output_dataset, center_timestamp, time_units_delta, daily, input_dataset
    use mo_datetime, only: datetime, timedelta
    use mo_timeseries, only: time_t, end_timestamp
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), intent(in) :: outfile !< Temporary NetCDF dataset path.
    integer(i4), intent(in), optional :: cache_size !< Number of time records to cache.
    logical, intent(in), optional :: static_contiguous !< Request contiguous static variables.
    type(datetime) :: start_time, end_time, current_time, ref_time
    type(timedelta) :: model_step
    type(grid_t), target :: grid, grd2
    type(output_dataset) :: out_ds
    type(input_dataset) :: in_ds
    type(time_t) :: time_axis
    type(datetime), allocatable :: times(:)
    real(dp), allocatable :: dem(:,:), height(:), heights(:), dem_read(:,:), height_read(:), h_chunk(:,:)
    real(sp), allocatable :: dem_sp(:,:)
    integer(i4), allocatable :: dem_i4(:,:), dem_int_read(:,:), height_i4(:)
    integer(i8), allocatable :: dem_i8(:,:)

    type(var), allocatable :: vars(:), in_vars(:)
    type(var) :: out_dem_meta, out_height_meta, in_dem_meta, in_height_meta
    real(dp) :: factor
    integer(i4) :: write_step
    character(:), allocatable :: delta
    real(dp), parameter :: t=1.0E-5_dp

    ! model time config
    start_time = datetime("2025-01-01")
    end_time = datetime("2025-01-15")
    ref_time = datetime("1970-01-01")
    model_step = timedelta(hours=1_i4)

    ! output time config
    write_step = daily
    delta = time_units_delta(write_step, center_timestamp)

    ! initialize grid from DEM ascii file
    call grid%from_ascii_file("./files/dem.asc")
    call grid%read_data("./files/dem.asc", dem)
    height = grid%pack(dem)
    height_i4 = grid%pack(nint(dem, i4))

    allocate(vars(0))
    call add_var(vars, var(name="dem", units="m", static=.true., allow_static=.true., dtype="f32", kind="dp"))
    call add_var(vars, var(name="dem_int", units="m", static=.true., allow_static=.true., dtype="i32", kind="i4"))
    call add_var(vars, var(name="height", units="m", avg=.true., static=.false., allow_static=.true.))
    allocate(in_vars(0))
    call add_var(in_vars, var(name="dem", units="m", static=.false., allow_static=.true., dtype="f32", kind="dp"))
    call add_var(in_vars, var(name="dem_int", units="m", static=.false., allow_static=.true., dtype="i32", kind="i4"))
    call add_var(in_vars, var(name="height", units="m", static=.false., allow_static=.true.))
    if (present(cache_size)) then
      if (present(static_contiguous)) then
        call out_ds%init( &
          & path=outfile, &
          & grid=grid, &
          & vars=vars, &
          & start_time=start_time, &
          & ref_time=ref_time, &
          & delta=delta, &
          & timestamp=center_timestamp, &
          & cache_size=cache_size, &
          & static_contiguous=static_contiguous)
      else
        call out_ds%init( &
          & path=outfile, &
          & grid=grid, &
          & vars=vars, &
          & start_time=start_time, &
          & ref_time=ref_time, &
          & delta=delta, &
          & timestamp=center_timestamp, &
          & cache_size=cache_size)
      end if
    else
      call out_ds%init( &
        & path=outfile, &
        & grid=grid, &
        & vars=vars, &
        & start_time=start_time, &
        & ref_time=ref_time, &
        & delta=delta, &
        & timestamp=center_timestamp)
    end if
    out_dem_meta = out_ds%meta("dem")
    out_height_meta = out_ds%meta("height")
    call test%assert_true(out_dem_meta%static, 'output meta keeps static flag')
    call test%assert_false(out_dem_meta%allow_static, 'output should ignore allow_static')
    call test%assert_false(out_height_meta%static, 'output meta keeps temporal flag')
    call test%assert_false(out_height_meta%allow_static, 'output should ignore allow_static')

    call out_ds%update("dem", height)
    call out_ds%update("dem_int", height_i4)
    call out_ds%write_static()

    ! model time loop
    current_time = start_time
    factor = 0.0_dp
    allocate(heights(grid%ncells), source=0.0_dp)
    do while(current_time < end_time)
      factor = factor + 0.01_dp
      if (current_time%date()==datetime("2025-01-10")) heights = heights + height * cos(factor)
      current_time = current_time + model_step
      call out_ds%update("height", height * cos(factor))
      if (current_time%is_new_day()) call out_ds%write(current_time)
    end do
    call out_ds%close()

    heights = heights / 24.0_dp

    call grd2%from_netcdf(outfile, "height")
    call test%assert_equal(grd2%ncells, grid%ncells, 'ncells compare')
    call test%assert_equal(grd2%nx, grid%nx, 'nx compare')
    call test%assert_equal(grd2%ny, grid%ny, 'ny compare')
    call test%assert_close(grd2%xllcorner, grid%xllcorner, t, 'xllcorner compare')
    call test%assert_close(grd2%yllcorner, grid%yllcorner, t, 'yllcorner compare')

    if (grid%ncells /= grd2%ncells .or. grid%nx /= grd2%nx .or. grid%ny /= grd2%ny) return

    call in_ds%init(outfile, grid=grd2, vars=in_vars)
    in_dem_meta = in_ds%meta("dem")
    in_height_meta = in_ds%meta("height")
    call test%assert_true(in_dem_meta%static, 'input auto-detect static variable')
    call test%assert_false(in_height_meta%static, 'input auto-detect temporal variable')
    call test%assert_false(in_dem_meta%allow_static, 'input meta should not expose allow_static as file metadata')
    call test%assert_false(in_height_meta%allow_static, 'input meta should not expose allow_static as file metadata')
    call test%assert_false(in_ds%static, 'input dataset should detect time dimension')
    time_axis = in_ds%time_axis()
    call test%assert_equal(time_axis%n_times(), 14_i4, 'input time axis length')
    call test%assert_equal(time_axis%timestamp, end_timestamp, 'input time axis uses end timestamps')
    call test%assert_true(allocated(time_axis%values), "input time axis values allocated")
    if (allocated(time_axis%values)) call test%assert_equal(time_axis%values, in_ds%t_values, "input time axis values")
    call test%assert_true(allocated(time_axis%bounds), "input time axis bounds allocated")
    if (allocated(time_axis%bounds)) then
      call test%assert_equal(shape(time_axis%bounds), [2, 14], "input time axis bounds shape")
      if (size(time_axis%bounds, 1) == 2) then
        call test%assert_equal((time_axis%bounds(1_i4, :)), in_ds%t_bounds(:size(in_ds%t_values)), "lower time bounds")
        call test%assert_equal((time_axis%bounds(2_i4, :)), in_ds%t_bounds(2_i4:), "upper time bounds")
      end if
    end if
    call test%assert_true(allocated(time_axis%units), "input time axis units allocated")
    if (allocated(time_axis%units)) call test%assert_equal(time_axis%units, in_ds%time_units, "input time axis units")

    allocate(dem_read(grid%nx, grid%ny))
    allocate(dem_sp(grid%nx, grid%ny))
    allocate(dem_i4(grid%nx, grid%ny))
    allocate(dem_int_read(grid%nx, grid%ny))
    allocate(dem_i8(grid%nx, grid%ny))
    allocate(height_read(grid%ncells))
    call in_ds%read("dem", data=dem_read)
    call in_ds%read("dem", data=dem_sp)
    call in_ds%read("dem", data=dem_i4)
    call in_ds%read("dem", data=dem_i8)
    call in_ds%read("dem_int", data=dem_int_read)
    call in_ds%read("height", data=height_read, current_time=datetime("2025-01-11"))
    call in_ds%read_chunk("height", &
      timeframe_start=datetime("2025-01-10"), &
      timeframe_end=datetime("2025-01-15"), &
      times=times, data=h_chunk)
    call in_ds%close()

    call test%assert_equal(dem_i4, nint(dem, i4), 'static read check i4')
    call test%assert_equal(dem_int_read, nint(dem, i4), 'static integer output read check i4')
    call test%assert_equal(dem_i8, nint(dem, i8), 'static read check i8')
    call test%assert_close(dem_sp, real(dem, sp), real(t, sp), 'static read check sp')
    call test%assert_close(dem_read, dem, t, 'static read check')
    call test%assert_close(height_read, heights, t, 'temporal read check')
    call test%assert_false(in_ds%flip_y, "not flipping input since grid is equal")
    call test%assert_true(allocated(times), "chunk time coordinates allocated")
    call test%assert_true(allocated(h_chunk), "height chunk allocated")
    if (.not. allocated(times)) return
    if (.not. allocated(h_chunk)) return
    call test%assert_equal(size(times), size(h_chunk, dim=2))
    call test%assert_greater(size(times), 0, "chunk contains records")
    if (size(times) == 0) return
    call test%assert_true(times(1)==datetime("2025-01-11"), 'checking start time frame')
    call test%assert_true(times(size(Times))==datetime("2025-01-15"), 'checking end time frame')
  end subroutine run_output_case

end program test_mo_grid_io
