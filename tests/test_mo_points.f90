program test_mo_points
  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i1, i2, i4, i8, dp, sp
  use mo_grid, only: grid_t, cartesian, spherical, bottom_up
  use mo_netcdf, only: NcDataset, NcVariable, NcDimension
  use mo_points, only: points_t
  use mo_points_io, only: add_var, var, points_output_dataset, points_series_output_dataset, points_input_dataset, &
                          points_id_index, points_id_indices
  use mo_grid_io, only: daily, hourly, monthly, start_timestamp, center_timestamp, end_timestamp
  use mo_points_regridder, only: nearest_grid_to_points_t, nearest_points_to_grid_t, nearest_points_to_points_t
  use mo_datetime, only: datetime
  use mo_timeseries, only: time_t
  implicit none

  type(test_suite) :: suite
  call suite%run('points_polygon_mask', test_points_polygon_mask)
  call suite%run('points_copy_to', test_points_copy_to)
  call suite%run('read_scc_gauges', test_read_scc_gauges)
  call suite%run('points_netcdf_roundtrip', test_points_netcdf_roundtrip)
  call suite%run('points_output_input', test_points_output_input)
  call suite%run('points_time_series_io', test_points_time_series_io)
  call suite%run('points_time_t_and_ids', test_points_time_t_and_ids)
  call suite%run('points_cf_packing', test_points_cf_packing)
  call suite%run('nearest_regridding', test_nearest_regridding)
  call suite%run('points_destroy', test_points_destroy)
  call suite%run('point_regridder_destroy', test_point_regridder_destroy)
  call suite%finish()

contains

  !> \brief Check polygon selection at boundaries and in spherical coordinates.
  subroutine test_points_polygon_mask(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t) :: points, sph_points
    real(dp) :: polygon(4, 2), sph_polygon(4, 2)
    logical, allocatable :: mask(:)

    call points%init([0.5_dp, 1.5_dp, 2.5_dp, 3.5_dp, 1.5_dp], &
                     [0.5_dp, 0.5_dp, 1.5_dp, 2.5_dp, 1.5_dp], coordsys=cartesian)

    polygon(1, :) = [1.5_dp, 0.5_dp]
    polygon(2, :) = [2.5_dp, 0.5_dp]
    polygon(3, :) = [2.5_dp, 2.5_dp]
    polygon(4, :) = [1.5_dp, 2.5_dp]
    call points%polygon_mask(polygon, mask)

    call test%assert_true(allocated(mask), "mask allocated")
    if (allocated(mask)) then
      call test%assert_equal(mask, [.false., .true., .true., .false., .true.], 'points inside and on the boundary')
    end if

    call sph_points%init([-44.5_dp, -42.5_dp, 315.5_dp], [70.0_dp, 70.0_dp, 70.0_dp], coordsys=spherical)

    sph_polygon(1, :) = [-45.0_dp, 69.0_dp]
    sph_polygon(2, :) = [-43.0_dp, 69.0_dp]
    sph_polygon(3, :) = [-43.0_dp, 71.0_dp]
    sph_polygon(4, :) = [-45.0_dp, 71.0_dp]
    call sph_points%polygon_mask(sph_polygon, mask)

    call test%assert_true(allocated(mask), "mask allocated")
    if (allocated(mask)) then
      call test%assert_equal(mask, [.true., .false., .false.], 'points polygon_mask uses stored spherical longitude convention')
    end if
  end subroutine test_points_polygon_mask

  !> \brief Check copying all or selected points while preserving their order.
  subroutine test_points_copy_to(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t) :: points, same, masked, boxed, both, empty, sph, sph_boxed
    logical :: point_mask(5), empty_mask(5)
    logical, allocatable :: selection(:)

    call points%init([0.0_dp, 1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], &
                     [0.0_dp, 1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], coordsys=cartesian)

    call points%copy_to(same)
    call test%assert_true(points%is_matching(same), 'points copy_to without selection preserves coordinates')
    call test%assert_equal(same%coordsys, cartesian, 'points copy_to preserves coordinate system')

    point_mask = [.true., .false., .true., .false., .true.]
    call points%copy_to(masked, mask=point_mask)
    call test%assert_equal(masked%n_points, 3_i8, 'points copy_to mask updates point count')
    call test%assert_true(allocated(masked%x), "masked%x allocated")
    if (allocated(masked%x)) then
      call test%assert_close(masked%x, [0.0_dp, 2.0_dp, 4.0_dp], 1.0e-12_dp, 'points copy_to mask preserves source order')
    end if
    call test%assert_true(allocated(masked%y), "masked%y allocated")
    if (allocated(masked%y)) call test%assert_close(masked%y, [0.0_dp, 2.0_dp, 4.0_dp], 1.0e-12_dp, 'points copy_to mask copies y')

    call points%copy_to(boxed, bbox=[1.0_dp, 1.0_dp, 3.0_dp, 3.0_dp])
    call test%assert_true(allocated(boxed%x), "boxed%x allocated")
    if (allocated(boxed%x)) then
      call test%assert_close(boxed%x, [1.0_dp, 2.0_dp, 3.0_dp], 1.0e-12_dp, 'points copy_to bbox includes boundaries')
    end if
    call test%assert_true(allocated(boxed%y), "boxed%y allocated")
    if (allocated(boxed%y)) call test%assert_close(boxed%y, [1.0_dp, 2.0_dp, 3.0_dp], 1.0e-12_dp, 'points copy_to bbox copies y')

    call points%copy_to(both, mask=point_mask, bbox=[1.0_dp, 1.0_dp, 3.0_dp, 3.0_dp], selection=selection)
    call test%assert_equal(both%n_points, 1_i8, 'points copy_to combines mask and bbox')
    call test%assert_true(allocated(both%x), "both%x allocated")
    if (allocated(both%x)) call test%assert_close(both%x, [2.0_dp], 1.0e-12_dp, 'points copy_to combined selection copies x')
    call test%assert_true(allocated(selection), "selection allocated")
    if (allocated(selection)) then
      call test%assert_equal(selection, [.false., .false., .true., .false., .false.], 'points copy_to returns generated selection')
    end if

    empty_mask = .false.
    call points%copy_to(empty, mask=empty_mask)
    call test%assert_equal(empty%n_points, 0_i8, 'points copy_to supports empty selections')
    call test%assert_true(allocated(empty%x), 'points copy_to allocates empty x')
    call test%assert_true(allocated(empty%y), 'points copy_to allocates empty y')

    call sph%init([-44.5_dp, -42.5_dp, 315.5_dp], [70.0_dp, 70.0_dp, 70.0_dp], coordsys=spherical)
    call sph%copy_to(sph_boxed, bbox=[-45.0_dp, 69.0_dp, -43.0_dp, 71.0_dp])
    call test%assert_true(allocated(sph_boxed%x), "sph_boxed%x allocated")
    if (allocated(sph_boxed%x)) then
      call test%assert_close(sph_boxed%x, [-44.5_dp], 1.0e-12_dp, 'points copy_to bbox uses stored longitudes')
    end if
    call test%assert_equal(sph_boxed%coordsys, spherical, 'points copy_to preserves spherical coordinate system')
  end subroutine test_points_copy_to

  !> \brief Read point coordinates and station identifiers from the gauge fixture.
  subroutine test_read_scc_gauges(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t), target :: points
    type(points_input_dataset) :: inp
    type(var), allocatable :: input_vars(:)
    integer(i4), allocatable :: ids(:)

    call points%from_netcdf("files/scc_gauges.nc", var="station")

    call test%assert_equal(points%coordsys, cartesian)
    call test%assert_equal(points%n_points, 3_i8)
    call test%assert_true(allocated(points%x), "points%x allocated")
    if (allocated(points%x)) call test%assert_equal(size(points%x, kind=i8), 3_i8)
    call test%assert_true(allocated(points%y), "points%y allocated")
    if (allocated(points%y)) call test%assert_equal(size(points%y, kind=i8), 3_i8)

    allocate(input_vars(0))
    call inp%init("files/scc_gauges.nc", vars=input_vars, points=points, points_init_var="station")
    call inp%get_ids(ids)
    call inp%close()
    call test%assert_true(allocated(ids), "ids allocated")
    if (allocated(ids)) call test%assert_equal(ids, [1_i4, 2_i4, 3_i4])
  end subroutine test_read_scc_gauges

  !> \brief Round-trip Cartesian and spherical coordinates through NetCDF.
  subroutine test_points_netcdf_roundtrip(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t) :: cart_points, sph_points, cart_read, sph_read
    type(NcDataset) :: nc
    type(NcVariable) :: var
    character(len=256) :: attr

    call cart_points%init([1.0_dp, 2.0_dp], [3.0_dp, 4.0_dp], coordsys=cartesian)
    call cart_points%to_netcdf("points_cart.nc")
    call cart_read%from_netcdf("points_cart.nc")
    call test%assert_equal(cart_read%coordsys, cartesian)
    call test%assert_true(cart_read%is_matching(cart_points))
    call test%assert_true(allocated(cart_read%x), "cart_read%x allocated")
    if (allocated(cart_read%x)) call test%assert_close(cart_read%x, cart_points%x, 1.0e-12_dp)
    call test%assert_true(allocated(cart_read%y), "cart_read%y allocated")
    if (allocated(cart_read%y)) call test%assert_close(cart_read%y, cart_points%y, 1.0e-12_dp)

    call cart_read%init([1.0_dp + 1.0e-8_dp, 2.0_dp], [3.0_dp, 4.0_dp], coordsys=cartesian)
    call test%assert_true(cart_read%is_matching(cart_points))
    call test%assert_false(cart_read%is_matching(cart_points, tol=1.0e-10_dp))

    nc = NcDataset("points_cart.nc", "r")
    var = nc%getVariable("x")
    call var%getAttribute("standard_name", attr)
    call test%assert_equal(trim(attr), "projection_x_coordinate")
    call nc%close()

    call sph_points%init([10.0_dp, 11.0_dp], [50.0_dp, 51.0_dp], coordsys=spherical)
    call sph_points%to_netcdf("points_spherical.nc")
    call sph_read%from_netcdf("points_spherical.nc")
    call test%assert_equal(sph_read%coordsys, spherical)
    call test%assert_true(allocated(sph_read%x), "sph_read%x allocated")
    if (allocated(sph_read%x)) call test%assert_close(sph_read%x, sph_points%x, 1.0e-12_dp)
    call test%assert_true(allocated(sph_read%y), "sph_read%y allocated")
    if (allocated(sph_read%y)) call test%assert_close(sph_read%y, sph_points%y, 1.0e-12_dp)
    nc = NcDataset("points_spherical.nc", "r")
    var = nc%getVariable("lon")
    call var%getAttribute("standard_name", attr)
    call test%assert_equal(trim(attr), "longitude")
    call nc%close()
  end subroutine test_points_netcdf_roundtrip

  !> \brief Round-trip point output, time coordinates, and static variable kinds.
  subroutine test_points_output_input(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t), target :: points, points_read
    type(points_output_dataset) :: out
    type(points_input_dataset) :: inp
    type(time_t) :: time_axis
    type(var), allocatable :: vars(:)
    type(var), allocatable :: static_vars(:)
    type(var) :: meta
    real(dp) :: values(3), read_values(3)
    real(dp), allocatable :: read_chunk(:, :)
    real(sp) :: values_sp(3), read_sp(3)
    integer(i1) :: values_i1(3), read_i1(3)
    integer(i2) :: values_i2(3), read_i2(3)
    integer(i4) :: values_i4(3), read_i4(3)
    integer(i8) :: values_i8(3), read_i8(3)
    integer(i4), allocatable :: ids_i4(:)
    integer(i8), allocatable :: ids_i8(:)
    type(datetime) :: start_time, expected_time
    type(datetime), allocatable :: times(:)

    call points%init([1.0_dp, 2.0_dp, 3.0_dp], [4.0_dp, 5.0_dp, 6.0_dp], coordsys=cartesian)
    allocate(vars(0))
    call add_var(vars, var(name="discharge", units="m3 s-1", static=.false., dtype="f64", kind="dp"))

    start_time = datetime("1990-01-01")
    call out%init("point_discharge.nc", points=points, vars=vars, start_time=start_time, point_dim_name="node")
    meta = out%meta("discharge")
    call test%assert_false(meta%static)
    call test%assert_equal(trim(meta%dtype), "f64")
    call test%assert_equal(trim(meta%kind), "dp")
    values = [10.0_dp, 20.0_dp, 30.0_dp]
    call out%update("discharge", values)
    call out%write(datetime("1990-01-02"))
    call out%close()

    call points_read%from_netcdf("point_discharge.nc", var="discharge")
    call test%assert_equal(points_read%n_points, 3_i8)
    call test%assert_true(allocated(points_read%x), "points_read%x allocated")
    if (allocated(points_read%x)) call test%assert_close(points_read%x, points%x, 1.0e-12_dp)
    call inp%init("point_discharge.nc", vars=vars, points=points_read)
    meta = inp%meta("discharge")
    call test%assert_false(meta%static)
    call test%assert_equal(trim(meta%dtype), "f64")
    call test%assert_equal(trim(meta%kind), "dp")
    call test%assert_equal(trim(meta%units), "m3 s-1")
    time_axis = inp%time_axis()
    call test%assert_equal(time_axis%n_times(), 1_i4)
    call test%assert_true(allocated(time_axis%values), "time_axis%values allocated")
    if (allocated(time_axis%values)) call test%assert_equal(time_axis%values, inp%t_values)
    call test%assert_true(allocated(time_axis%bounds), "time bounds allocated")
    if (allocated(time_axis%bounds)) then
      call test%assert_equal(size(time_axis%bounds, 1), 2, "time bounds row count")
      if (size(time_axis%bounds, 1) == 2) then
        call test%assert_equal((time_axis%bounds(1_i4, :)), inp%t_bounds(:size(inp%t_values)))
        call test%assert_equal((time_axis%bounds(2_i4, :)), inp%t_bounds(2_i4:))
      end if
    end if
    call test%assert_true(allocated(time_axis%units), "time_axis%units allocated")
    if (allocated(time_axis%units)) call test%assert_equal(trim(time_axis%units), trim(inp%time_units))
    call inp%read("discharge", read_values, current_time=datetime("1990-01-02"))
    call test%assert_close(read_values, values, 1.0e-12_dp)
    call inp%read_chunk("discharge", read_chunk, datetime("1990-01-01"), datetime("1990-01-02"), times)
    call inp%close()
    if (check_matrix_shape(test, read_chunk, [3_i4, 1_i4], "read_chunk")) then
      call test%assert_close(read_chunk(:, 1), values, 1.0e-12_dp)
    end if
    call test%assert_true(allocated(times), "chunk time coordinates allocated")
    if (allocated(times)) then
      call test%assert_equal(size(times), 1)
      expected_time = datetime("1990-01-02")
      if (size(times) == 1) call test%assert_equal(times(1)%str(), expected_time%str())
    end if

    allocate(static_vars(0))
    call add_var(static_vars, var(name="height_sp", static=.true., dtype="f32", kind="sp"))
    call add_var(static_vars, var(name="code_i1", static=.true., dtype="i8", kind="i1"))
    call add_var(static_vars, var(name="code_i2", static=.true., dtype="i16", kind="i2"))
    call add_var(static_vars, var(name="code_i4", static=.true., dtype="i32", kind="i4"))
    call add_var(static_vars, var(name="code_i8", static=.true., dtype="i64", kind="i8"))
    call out%init("point_static_kinds.nc", points=points, vars=static_vars)
    meta = out%meta("height_sp")
    call test%assert_true(meta%static)
    call test%assert_equal(trim(meta%dtype), "f32")
    call test%assert_equal(trim(meta%kind), "sp")
    values_sp = [1.0_sp, 2.0_sp, 3.0_sp]
    values_i1 = [1_i1, 2_i1, 3_i1]
    values_i2 = [10_i2, 20_i2, 30_i2]
    values_i4 = [100_i4, 200_i4, 300_i4]
    values_i8 = [1000_i8, 2000_i8, 3000_i8]
    call out%update("height_sp", values_sp)
    call out%update("code_i1", values_i1)
    call out%update("code_i2", values_i2)
    call out%update("code_i4", values_i4)
    call out%update("code_i8", values_i8)
    call out%write_static()
    call out%close()

    call inp%init("point_static_kinds.nc", vars=static_vars, points=points)
    call inp%read("height_sp", read_sp)
    call inp%read("code_i1", read_i1)
    call inp%read("code_i2", read_i2)
    call inp%read("code_i4", read_i4)
    call inp%read("code_i8", read_i8)
    call inp%get_ids(ids_i4, id_name="code_i4")
    call inp%get_ids(ids_i8)
    call inp%close()
    call test%assert_close(read_sp, values_sp, 1.0e-6_sp)
    call test%assert_equal(read_i1, values_i1)
    call test%assert_equal(read_i2, values_i2)
    call test%assert_equal(read_i4, values_i4)
    call test%assert_equal(read_i8, values_i8)
    call test%assert_true(allocated(ids_i4), "ids_i4 allocated")
    if (allocated(ids_i4)) call test%assert_equal(ids_i4, values_i4)
    call test%assert_true(allocated(ids_i8), "ids_i8 allocated")
    if (allocated(ids_i8)) call test%assert_equal(ids_i8, [1_i8, 2_i8, 3_i8])
  end subroutine test_points_output_input

  !> \brief Read and write time series in both supported point layouts.
  subroutine test_points_time_series_io(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t), target :: points, points_read
    type(points_output_dataset) :: out
    type(points_series_output_dataset) :: series_out
    type(points_input_dataset) :: inp
    type(var), allocatable :: vars(:)
    type(var), allocatable :: mixed_vars(:)
    type(NcDataset) :: nc
    type(NcVariable) :: nc_var, time_var, bnds_var
    type(NcDimension) :: node_dim, time_dim, bnds_dim
    type(NcDimension), allocatable :: dims(:)
    type(time_t) :: time_axis
    type(var) :: meta
    real(dp) :: values_1(3), values_2(3), read_values(3)
    real(dp), allocatable :: read_chunk(:, :), read_series_matrix(:, :), read_series(:)
    real(dp) :: slice_data(3, 2), expected_slice_series(2, 3), series_data(2, 3)
    integer(i4) :: codes_1(3), codes_2(3), station_ids(3)
    integer(i4), allocatable :: read_codes(:), read_station_ids(:)
    integer(i4) :: tvals(2), tbnds(2, 2)
    character(len=64) :: dim_name
    type(datetime), allocatable :: times(:)

    call points%init([1.0_dp, 2.0_dp, 3.0_dp], [4.0_dp, 5.0_dp, 6.0_dp], coordsys=cartesian)
    allocate(vars(0))
    call add_var(vars, var(name="discharge", units="m3 s-1", static=.false., dtype="f64", kind="dp"))

    call out%init("point_discharge_series_layout.nc", points=points, vars=vars, start_time=datetime("1990-01-01"), &
                  point_dim_name="node", time_series=.true.)
    values_1 = [10.0_dp, 20.0_dp, 30.0_dp]
    values_2 = [11.0_dp, 21.0_dp, 31.0_dp]
    call out%update("discharge", values_1)
    call out%write(datetime("1990-01-02"))
    call out%update("discharge", values_2)
    call out%write(datetime("1990-01-03"))
    call out%close()

    nc = NcDataset("point_discharge_series_layout.nc", "r")
    nc_var = nc%getVariable("discharge")
    dims = nc_var%getDimensions()
    call test%assert_equal(size(dims), 2, "discharge variable rank")
    if (size(dims) == 2) then
      dim_name = dims(1)%getName()
      call test%assert_equal(trim(dim_name), "time")
      dim_name = dims(2)%getName()
      call test%assert_equal(trim(dim_name), "node")
    end if
    call nc%close()

    call points_read%from_netcdf("point_discharge_series_layout.nc", var="discharge")
    call inp%init("point_discharge_series_layout.nc", vars=vars, points=points_read)
    call test%assert_true(inp%is_time_series_layout("discharge"))
    call inp%read("discharge", read_values, current_time=datetime("1990-01-02"))
    call test%assert_close(read_values, values_1, 1.0e-12_dp)
    call inp%read_chunk("discharge", read_chunk, datetime("1990-01-01"), datetime("1990-01-03"))
    if (check_matrix_shape(test, read_chunk, [3_i4, 2_i4], "read_chunk")) then
      call test%assert_close(read_chunk(:, 2), values_2, 1.0e-12_dp)
    end if
    call inp%read_series("discharge", read_series_matrix, datetime("1990-01-01"), datetime("1990-01-03"))
    if (check_matrix_shape(test, read_series_matrix, [2_i4, 3_i4], "read_series_matrix")) then
      call test%assert_close((read_series_matrix(2, :)), values_2, 1.0e-12_dp)
    end if
    call inp%read_series("discharge", 2_i8, read_series, times=times)
    call inp%close()
    call test%assert_true(allocated(read_series), "read_series allocated")
    if (allocated(read_series)) call test%assert_close(read_series, [20.0_dp, 21.0_dp], 1.0e-12_dp)
    call test%assert_true(allocated(times), "series time coordinates allocated")
    if (allocated(times)) call test%assert_equal(size(times), 2)

    tvals = [1_i4, 2_i4]
    tbnds(:, 1) = [0_i4, 1_i4]
    tbnds(:, 2) = [1_i4, 2_i4]
    call time_axis%init_cf(tvals, "days since 1990-01-01 00:00:00", bounds=tbnds)
    allocate(mixed_vars(0))
    call add_var(mixed_vars, var(name="discharge", units="m3 s-1", static=.false., dtype="f64", kind="dp"))
    call add_var(mixed_vars, var(name="code", static=.false., dtype="i32", kind="i4"))
    call series_out%init("point_series_writer.nc", points=points, vars=mixed_vars, time_axis=time_axis, point_dim_name="station")
    meta = series_out%meta("code")
    call test%assert_false(meta%static)
    call test%assert_equal(trim(meta%dtype), "i32")
    call test%assert_equal(trim(meta%kind), "i4")
    station_ids = [101_i4, 102_i4, 103_i4]
    call series_out%set_ids(station_ids, long_name="station ID")
    call series_out%write_series("discharge", 1_i8, [100.0_dp, 101.0_dp])
    call series_out%write_series("discharge", 2_i8, [200.0_dp, 201.0_dp])
    call series_out%write_series("discharge", 3_i8, [300.0_dp, 301.0_dp])
    codes_1 = [1_i4, 2_i4, 3_i4]
    codes_2 = [4_i4, 5_i4, 6_i4]
    call series_out%write_series("code", 1_i8, [codes_1(1), codes_2(1)])
    call series_out%write_series("code", 2_i8, [codes_1(2), codes_2(2)])
    call series_out%write_series("code", 3_i8, [codes_1(3), codes_2(3)])
    call series_out%close()

    call inp%init("point_series_writer.nc", vars=mixed_vars, points=points)
    time_axis = inp%time_axis()
    call test%assert_true(allocated(time_axis%values), "time_axis%values allocated")
    if (allocated(time_axis%values)) call test%assert_equal(time_axis%values, tvals)
    call test%assert_true(allocated(time_axis%bounds), "time bounds allocated")
    if (allocated(time_axis%bounds)) call test%assert_equal(time_axis%bounds, tbnds)
    call test%assert_true(allocated(time_axis%units), "time_axis%units allocated")
    if (allocated(time_axis%units)) call test%assert_equal(trim(time_axis%units), "days since 1990-01-01 00:00:00")
    call inp%read_series("discharge", read_series_matrix)
    if (check_matrix_shape(test, read_series_matrix, [2_i4, 3_i4], "read_series_matrix")) then
      call test%assert_close((read_series_matrix(1, :)), [100.0_dp, 200.0_dp, 300.0_dp], 1.0e-12_dp)
      call test%assert_close((read_series_matrix(2, :)), [101.0_dp, 201.0_dp, 301.0_dp], 1.0e-12_dp)
    end if
    call inp%read_series("discharge", 3_i8, read_series)
    call test%assert_true(allocated(read_series), "read_series allocated")
    if (allocated(read_series)) call test%assert_close(read_series, [300.0_dp, 301.0_dp], 1.0e-12_dp)
    call inp%read_series("code", 2_i8, read_codes)
    call test%assert_true(allocated(read_codes), "read_codes allocated")
    if (allocated(read_codes)) call test%assert_equal(read_codes, [2_i4, 5_i4])
    call inp%get_ids(read_station_ids)
    call test%assert_true(allocated(read_station_ids), "read_station_ids allocated")
    if (allocated(read_station_ids)) call test%assert_equal(read_station_ids, station_ids)
    call inp%close()

    series_data(1, :) = [10.0_dp, 20.0_dp, 30.0_dp]
    series_data(2, :) = [11.0_dp, 21.0_dp, 31.0_dp]
    call series_out%init("point_series_matrix_writer.nc", points=points, vars=vars, time_axis=time_axis, point_dim_name="station")
    call series_out%write_series("discharge", series_data)
    call series_out%close()

    call inp%init("point_series_matrix_writer.nc", vars=vars, points=points)
    call inp%read_series("discharge", read_series_matrix)
    call test%assert_true(allocated(read_series_matrix), "read_series_matrix allocated")
    if (allocated(read_series_matrix)) call test%assert_close(read_series_matrix, series_data, 1.0e-12_dp)
    call inp%close()

    call time_axis%init_cf([372_i4, 1092_i4], "hours since 2000-01-01 00:00:00")
    call series_out%init("point_series_instant_writer.nc", points=points, vars=vars, time_axis=time_axis, point_dim_name="station")
    call series_out%write_series("discharge", 1_i8, [10.0_dp, 11.0_dp])
    call series_out%write_series("discharge", 2_i8, [20.0_dp, 21.0_dp])
    call series_out%write_series("discharge", 3_i8, [30.0_dp, 31.0_dp])
    call series_out%close()

    nc = NcDataset("point_series_instant_writer.nc", "r")
    call test%assert_false(nc%hasVariable("time_bnds"))
    time_var = nc%getVariable("time")
    call test%assert_false(time_var%hasAttribute("bounds"))
    nc_var = nc%getVariable("discharge")
    dims = nc_var%getDimensions()
    call test%assert_equal(size(dims), 2, "discharge variable rank")
    if (size(dims) == 2) then
      dim_name = dims(1)%getName()
      call test%assert_equal(trim(dim_name), "time")
      dim_name = dims(2)%getName()
      call test%assert_equal(trim(dim_name), "station")
    end if
    call nc%close()

    call inp%init("point_series_instant_writer.nc", vars=vars, points=points)
    call inp%read_series("discharge", 2_i8, read_series)
    call test%assert_true(allocated(read_series), "read_series allocated")
    if (allocated(read_series)) call test%assert_close(read_series, [20.0_dp, 21.0_dp], 1.0e-12_dp)
    call inp%close()

    call inp%init("point_series_instant_writer.nc", vars=vars, points=points, timestamp=center_timestamp)
    time_axis = inp%time_axis()
    call test%assert_equal(time_axis%timestep, monthly)
    call test%assert_true(allocated(time_axis%bounds), "monthly time bounds allocated")
    if (allocated(time_axis%bounds)) then
      call test%assert_equal(shape(time_axis%bounds), [2, 2], "monthly time bounds shape")
      if (size(time_axis%bounds, 2) == 2) then
        call test%assert_equal(time_axis%bounds(:, 1_i4), [0_i4, 744_i4])
        call test%assert_equal(time_axis%bounds(:, 2_i4), [744_i4, 1440_i4])
      end if
    end if
    call inp%close()

    nc = NcDataset("point_mixed_layout.nc", "w")
    call points%to_netcdf(nc, point_dim_name="node")
    node_dim = nc%getDimension("node")
    time_dim = nc%setDimension("time", 2_i4)
    bnds_dim = nc%setDimension("bnds", 2_i4)
    time_var = nc%setVariable("time", "f64", [time_dim])
    call time_var%setAttribute("standard_name", "time")
    call time_var%setAttribute("axis", "T")
    call time_var%setAttribute("units", "days since 1990-01-01 00:00:00")
    call time_var%setAttribute("bounds", "time_bnds")
    call time_var%setData(tvals)
    bnds_var = nc%setVariable("time_bnds", "f64", [bnds_dim, time_dim])
    call bnds_var%setData(tbnds)
    nc_var = nc%setVariable("slice", "f64", [node_dim, time_dim])
    call nc_var%setAttribute("coordinates", "x y")
    slice_data(:, 1) = [1.0_dp, 2.0_dp, 3.0_dp]
    slice_data(:, 2) = [4.0_dp, 5.0_dp, 6.0_dp]
    call nc_var%setData(slice_data)
    nc_var = nc%setVariable("series", "f64", [time_dim, node_dim])
    call nc_var%setAttribute("coordinates", "x y")
    series_data(1, :) = [10.0_dp, 20.0_dp, 30.0_dp]
    series_data(2, :) = [11.0_dp, 21.0_dp, 31.0_dp]
    call nc_var%setData(series_data)
    call nc%close()

    deallocate(mixed_vars)
    allocate(mixed_vars(0))
    call add_var(mixed_vars, var(name="slice", static=.false., dtype="f64", kind="dp"))
    call add_var(mixed_vars, var(name="series", static=.false., dtype="f64", kind="dp"))
    call inp%init("point_mixed_layout.nc", vars=mixed_vars, points=points)
    call test%assert_false(inp%is_time_series_layout("slice"))
    call test%assert_true(inp%is_time_series_layout("series"))
    call inp%read("slice", read_values, current_time=datetime("1990-01-03"))
    call test%assert_close(read_values, slice_data(:, 2), 1.0e-12_dp)
    call inp%read("series", read_values, current_time=datetime("1990-01-02"))
    call test%assert_close(read_values, (series_data(1, :)), 1.0e-12_dp)
    call inp%read_series("slice", read_series_matrix, datetime("1990-01-01"), datetime("1990-01-03"))
    ! Materialize the transposed reference before passing it to the assumed-rank assertion.
    expected_slice_series = transpose(slice_data)
    if (check_matrix_shape(test, read_series_matrix, [2_i4, 3_i4], "read_series_matrix")) then
      call test%assert_close(read_series_matrix, expected_slice_series, 1.0e-12_dp, "slice read in time-by-point order")
    end if
    call inp%read_series("series", read_series_matrix, datetime("1990-01-01"), datetime("1990-01-03"))
    if (check_matrix_shape(test, read_series_matrix, [2_i4, 3_i4], "read_series_matrix")) then
      call test%assert_close(read_series_matrix, series_data, 1.0e-12_dp)
    end if
    call inp%read_series("series", 2_i8, read_series)
    call test%assert_true(allocated(read_series), "read_series allocated")
    if (allocated(read_series)) call test%assert_close(read_series, [20.0_dp, 21.0_dp], 1.0e-12_dp)
    call inp%close()
  end subroutine test_points_time_series_io

  !> \brief Check CF time values and point identifier lookup.
  subroutine test_points_time_t_and_ids(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(time_t) :: time_axis
    integer(i4), allocatable :: values(:), bounds(:, :)
    integer(i8) :: idx
    integer(i8) :: indices(2)
    character(:), allocatable :: units

    call time_axis%init(datetime("1990-01-01"), datetime("1990-01-03"), timestep=daily, timestamp=end_timestamp)
    call time_axis%to_cf(values, bounds, units)
    call test%assert_true(allocated(values), "values allocated")
    if (allocated(values)) call test%assert_equal(values, [1_i4, 2_i4])
    call test%assert_true(allocated(bounds), "exported time bounds allocated")
    if (allocated(bounds)) then
      call test%assert_equal(shape(bounds), [2, 2], "exported time bounds shape")
      if (size(bounds, 2) >= 1) call test%assert_equal(bounds(:, 1), [0_i4, 1_i4])
    end if
    call test%assert_true(allocated(units), "units allocated")
    if (allocated(units)) call test%assert_equal(trim(units), "days since 1990-01-01 00:00:00")

    call time_axis%init(datetime("1990-01-01"), datetime("1990-01-01 02:00:00"), timestep=hourly, timestamp=center_timestamp)
    call time_axis%to_cf(values, bounds, units)
    call test%assert_true(allocated(values), "values allocated")
    if (allocated(values)) call test%assert_equal(values, [30_i4, 90_i4])
    call test%assert_true(allocated(bounds), "exported time bounds allocated")
    if (allocated(bounds)) then
      call test%assert_equal(shape(bounds), [2, 2], "exported time bounds shape")
      if (size(bounds, 2) >= 2) call test%assert_equal(bounds(:, 2), [60_i4, 120_i4])
    end if
    call test%assert_true(allocated(units), "units allocated")
    if (allocated(units)) call test%assert_equal(trim(units), "minutes since 1990-01-01 00:00:00")

    call time_axis%init(datetime("1990-01-01"), datetime("1990-01-03"), timestep=daily, &
                        timestamp=start_timestamp, ref_time=datetime("1989-12-31"))
    call time_axis%to_cf(values, bounds, units)
    call test%assert_true(allocated(values), "values allocated")
    if (allocated(values)) call test%assert_equal(values, [1_i4, 2_i4])
    call test%assert_true(allocated(units), "units allocated")
    if (allocated(units)) call test%assert_equal(trim(units), "days since 1989-12-31 00:00:00")

    idx = points_id_index([11_i4, 22_i4, 33_i4], 22_i4)
    call test%assert_equal(idx, 2_i8)
    indices = points_id_indices([11_i8, 22_i8, 33_i8], [33_i8, 11_i8])
    call test%assert_equal(indices, [3_i8, 1_i8])
  end subroutine test_points_time_t_and_ids

  !> \brief Check packed values, missing data, validity limits, and typed reads.
  subroutine test_points_cf_packing(test)
    use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan, ieee_value
    use mo_constants, only: nodata_dp, nodata_sp, nodata_i4
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t), target :: points
    type(points_output_dataset) :: out
    type(points_series_output_dataset) :: series_out
    type(points_input_dataset) :: inp
    type(NcDataset) :: nc
    type(NcVariable) :: nc_var
    type(NcDimension) :: point_dim
    type(time_t) :: axis
    type(var), allocatable :: vars(:), series_vars(:), integer_vars(:)
    type(var) :: meta
    real(sp) :: sp_factor(3), sp_double(3), read_sp(3)
    real(dp) :: dp_offset(3), dp_double(3), read_dp(3)
    real(dp) :: expected_validity(3)
    real(dp) :: series_data(2, 3)
    real(dp), allocatable :: series_read(:, :)
    integer(i2) :: raw(3)
    integer(i4) :: read_i4(3), tvals(2), tbnds(2, 2)
    integer(i4), allocatable :: series_read_i4(:, :), series_one_i4(:)

    call points%init([1.0_dp, 2.0_dp, 3.0_dp], [4.0_dp, 5.0_dp, 6.0_dp], coordsys=cartesian)
    allocate(vars(0))
    call add_var(vars, var(name="sp_f32", static=.true., dtype="i16", kind="sp", &
                           scale_factor=0.5_dp))
    call add_var(vars, var(name="sp_f64", static=.true., dtype="i16", kind="sp", scale_dtype="f64", &
                           scale_factor=0.5_dp, add_offset=10.0_dp))
    call add_var(vars, var(name="dp_f32", static=.true., dtype="i16", scale_dtype="f32", &
                           add_offset=10.0_dp))
    call add_var(vars, var(name="dp_f64", static=.true., dtype="i32", &
                           scale_factor=0.25_dp, add_offset=100.0_dp))

    sp_factor = [1.0_sp, 2.0_sp, nodata_sp]
    sp_double = [10.0_sp, 10.5_sp, 11.0_sp]
    dp_offset = [10.0_dp, 11.0_dp, 12.0_dp]
    dp_double = [100.0_dp, 100.25_dp, ieee_value(0.0_dp, ieee_quiet_nan)]
    call out%init("point_cf_packing.nc", points=points, vars=vars)
    meta = out%meta("sp_f32")
    call test%assert_equal(trim(meta%scale_dtype), "f32")
    meta = out%meta("dp_f32")
    call test%assert_equal(trim(meta%kind), "dp", "explicit scale dtype does not change omitted kind")
    meta = out%meta("dp_f64")
    call test%assert_equal(trim(meta%scale_dtype), "f64", "scale dtype follows default dp kind")
    call out%update("sp_f32", sp_factor)
    call out%update("sp_f64", sp_double)
    call out%update("dp_f32", dp_offset)
    call out%update("dp_f64", dp_double)
    call out%write_static()
    call out%close()

    nc = NcDataset("point_cf_packing.nc", "r")
    nc_var = nc%getVariable("sp_f32")
    call test%assert_equal(trim(nc_var%getAttributeDtype("scale_factor")), "f32")
    call test%assert_false(nc_var%hasAttribute("add_offset"), "factor-only output omits add_offset")
    call nc_var%readInto(raw)
    call test%assert_equal(raw, [2_i2, 4_i2, -9999_i2], "point writer stores raw integer codes")
    nc_var = nc%getVariable("sp_f64")
    call test%assert_equal(trim(nc_var%getAttributeDtype("scale_factor")), "f64")
    nc_var = nc%getVariable("dp_f32")
    call test%assert_false(nc_var%hasAttribute("scale_factor"), "offset-only output omits scale_factor")
    call test%assert_equal(trim(nc_var%getAttributeDtype("add_offset")), "f32")
    call nc%close()

    call inp%init("point_cf_packing.nc", vars=vars, points=points)
    meta = inp%meta("dp_f32")
    call test%assert_equal(trim(meta%kind), "dp")
    call test%assert_equal(trim(meta%scale_dtype), "f32")
    call inp%read("sp_f32", read_dp)
    call test%assert_close(read_dp, real(sp_factor, dp), 1.0e-12_dp)
    call test%assert_equal(read_dp(3), nodata_dp)
    call inp%read("sp_f64", read_dp)
    call test%assert_close(read_dp, real(sp_double, dp), 1.0e-12_dp)
    call inp%read("dp_f32", read_sp)
    call test%assert_close(read_sp, real(dp_offset, sp), 1.0e-6_sp)
    call inp%read("dp_f64", read_sp)
    call test%assert_close(read_sp, [100.0_sp, 100.25_sp, nodata_sp], 1.0e-6_sp)
    call inp%read("sp_f64", read_i4)
    call test%assert_equal(read_i4, [10_i4, 10_i4, 11_i4], "packed point values truncate toward zero into integers")
    call inp%read("dp_f64", read_i4)
    call test%assert_equal(read_i4, [100_i4, 100_i4, nodata_i4], "packed point missing maps to integer nodata")
    call inp%close()

    allocate(integer_vars(0))
    call add_var(integer_vars, var(name="sp_f64", static=.true., kind="i4"))
    call inp%init("point_cf_packing.nc", vars=integer_vars, points=points)
    meta = inp%meta("sp_f64")
    call test%assert_equal(trim(meta%kind), "i4", "packed input permits integer metadata kind")
    call inp%read("sp_f64", read_i4)
    call inp%close()
    call test%assert_equal(read_i4, [10_i4, 10_i4, 11_i4])

    tvals = [1_i4, 2_i4]
    tbnds(:, 1) = [0_i4, 1_i4]
    tbnds(:, 2) = [1_i4, 2_i4]
    call axis%init_cf(tvals, "days since 2000-01-01 00:00:00", bounds=tbnds)
    allocate(series_vars(0))
    call add_var(series_vars, var(name="series", dtype="i16", scale_factor=0.5_dp, add_offset=0.0_dp))
    series_data(1, :) = [1.0_dp, 2.0_dp, 3.0_dp]
    series_data(2, :) = [1.5_dp, 2.5_dp, 3.5_dp]
    call series_out%init("point_cf_packing_series.nc", points=points, vars=series_vars, time_axis=axis)
    call series_out%write_series("series", series_data)
    call series_out%close()
    call inp%init("point_cf_packing_series.nc", vars=series_vars, points=points)
    call inp%read_series("series", series_read)
    call inp%read_series("series", series_read_i4)
    call inp%read_series("series", 2_i8, series_one_i4)
    call inp%close()
    call test%assert_true(allocated(series_read), "series_read allocated")
    if (allocated(series_read)) call test%assert_close(series_read, series_data, 1.0e-12_dp)
    call test%assert_true(allocated(series_read_i4), "series_read_i4 allocated")
    if (allocated(series_read_i4)) then
      call test%assert_equal(series_read_i4, reshape([1_i4, 1_i4, 2_i4, 2_i4, 3_i4, 3_i4], [2_i4, 3_i4]))
    end if
    call test%assert_true(allocated(series_one_i4), "series_one_i4 allocated")
    if (allocated(series_one_i4)) then
      call test%assert_equal(series_one_i4, [2_i4, 2_i4], "packed single-point series read into integers")
    end if

    nc = NcDataset("point_cf_packing_validity.nc", "w")
    call points%to_netcdf(nc)
    point_dim = nc%getDimension("point")
    nc_var = nc%setVariable("validity", "i16", [point_dim])
    call nc_var%setAttribute("scale_factor", 0.5_sp)
    call nc_var%setAttribute("add_offset", 100.0_sp)
    call nc_var%setAttribute("valid_min", 0_i2)
    raw = [-10_i2, 0_i2, 10_i2]
    call nc_var%setData(raw)
    call nc%close()
    deallocate(vars)
    allocate(vars(0))
    call add_var(vars, var(name="validity", static=.true.))
    call inp%init("point_cf_packing_validity.nc", vars=vars, points=points)
    call inp%read("validity", read_dp)
    call inp%close()
    expected_validity = [nodata_dp, 100.0_dp, 105.0_dp]
    call test%assert_close(read_dp, expected_validity, 1.0e-12_dp, "packed validity limits apply before unpacking")
  end subroutine test_points_cf_packing

  !> \brief Check nearest-neighbor mappings between points and grids.
  subroutine test_nearest_regridding(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(points_t), target :: target_points, source_points, target_points_2
    type(nearest_grid_to_points_t) :: grid_to_points
    type(nearest_points_to_grid_t) :: points_to_grid
    type(nearest_points_to_points_t) :: points_to_points
    real(dp) :: grid_data(4), point_data(3), out_points(3), out_grid(4), out_points_2(2)

    call grid%init(nx=2_i4, ny=2_i4, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
                   coordsys=cartesian, y_direction=bottom_up)
    call target_points%init([0.45_dp, 1.45_dp, 0.45_dp], [0.45_dp, 0.45_dp, 1.45_dp], coordsys=cartesian)
    grid_data = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]
    call grid_to_points%init(source_grid=grid, target_points=target_points)
    call grid_to_points%execute(grid_data, out_points)
    call test%assert_close(out_points, [1.0_dp, 2.0_dp, 3.0_dp], 1.0e-12_dp)

    call source_points%init([0.0_dp, 2.0_dp, 4.0_dp], [0.0_dp, 0.0_dp, 0.0_dp], coordsys=cartesian)
    call target_points_2%init([0.2_dp, 3.6_dp], [0.0_dp, 0.0_dp], coordsys=cartesian)
    point_data = [5.0_dp, 6.0_dp, 7.0_dp]
    call points_to_points%init(source_points=source_points, target_points=target_points_2)
    call points_to_points%execute(point_data, out_points_2)
    call test%assert_close(out_points_2, [5.0_dp, 7.0_dp], 1.0e-12_dp)

    call points_to_grid%init(source_points=source_points, target_grid=grid)
    call points_to_grid%execute(point_data, out_grid)
    call test%assert_close(out_grid, [5.0_dp, 6.0_dp, 5.0_dp, 6.0_dp], 1.0e-12_dp)
  end subroutine test_nearest_regridding

  !> \brief Check repeated destruction and reuse of a point collection.
  subroutine test_points_destroy(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(points_t) :: points

    call points%destroy()
    call points%destroy()
    call test%assert_equal(points%n_points, 0_i8)

    call points%init([1.0_dp, 2.0_dp], [3.0_dp, 4.0_dp], coordsys=spherical)
    call points%destroy()
    call points%destroy()
    call test%assert_equal(points%n_points, 0_i8)
    call test%assert_equal(points%coordsys, cartesian)
    call test%assert_false(allocated(points%x))
    call test%assert_false(allocated(points%y))

    call points%init([5.0_dp], [6.0_dp])
    call test%assert_equal(points%n_points, 1_i8)
    call test%assert_true(allocated(points%x), "point x coordinates allocated")
    if (allocated(points%x)) call test%assert_equal(points%x, [5.0_dp])
  end subroutine test_points_destroy

  !> \brief Check regridder cleanup and reuse of point and grid geometry.
  subroutine test_point_regridder_destroy(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(points_t), target :: points
    type(nearest_grid_to_points_t) :: grid_to_points
    type(nearest_points_to_grid_t) :: points_to_grid
    type(nearest_points_to_points_t) :: points_to_points
    real(dp) :: result(1)

    call grid_to_points%destroy()
    call points_to_grid%destroy()
    call points_to_points%destroy()
    call grid%init(nx=1_i4, ny=1_i4, cellsize=1.0_dp)
    call points%init([0.5_dp], [0.5_dp])

    call grid_to_points%init(grid, points)
    call points_to_grid%init(points, grid)
    call points_to_points%init(points, points)
    call test%assert_true(allocated(grid_to_points%id_map))
    call test%assert_true(allocated(points_to_grid%id_map))
    call test%assert_true(allocated(points_to_points%id_map))

    call grid_to_points%destroy()
    call points_to_grid%destroy()
    call points_to_points%destroy()
    call grid_to_points%destroy()
    call points_to_grid%destroy()
    call points_to_points%destroy()
    call test%assert_false(allocated(grid_to_points%id_map))
    call test%assert_false(allocated(points_to_grid%id_map))
    call test%assert_false(allocated(points_to_points%id_map))
    call test%assert_false(associated(grid_to_points%source_grid))
    call test%assert_false(associated(grid_to_points%target_points))
    call test%assert_false(associated(points_to_grid%source_points))
    call test%assert_false(associated(points_to_grid%target_grid))
    call test%assert_false(associated(points_to_points%source_points))
    call test%assert_false(associated(points_to_points%target_points))
    call test%assert_equal(grid%ncells, 1_i8)
    call test%assert_equal(points%n_points, 1_i8)

    call grid_to_points%init(grid, points)
    call grid_to_points%execute([2.0_dp], result)
    call test%assert_close(result, [2.0_dp], 0.0_dp)
    call points_to_grid%init(points, grid)
    call points_to_grid%execute([3.0_dp], result)
    call test%assert_close(result, [3.0_dp], 0.0_dp)
    call points_to_points%init(points, points)
    call points_to_points%execute([4.0_dp], result)
    call test%assert_close(result, [4.0_dp], 0.0_dp)
  end subroutine test_point_regridder_destroy

  !> \brief Check an allocated matrix before comparing any section of it.
  logical function check_matrix_shape(test, matrix, extents, name) result(matches)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable, intent(in) :: matrix(:,:) !< Returned point data.
    integer(i4), intent(in) :: extents(2) !< Expected matrix shape.
    character(*), intent(in) :: name !< Label for the matrix being checked.

    matches = allocated(matrix)
    call test%assert_true(matches, name // " allocated")
    if (.not. matches) return
    call test%assert_equal(shape(matrix, kind=i4), extents, name // " shape")
    matches = all(shape(matrix, kind=i4) == extents)
  end function check_matrix_shape

end program test_mo_points
