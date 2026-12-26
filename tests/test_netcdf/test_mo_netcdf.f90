program test_mo_netcdf
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind  , only : i1, i2, i4, i8, sp, dp
  use mo_netcdf, only : NcDataset, NcDimension, NcVariable, NF90_FILL, NF90_NOFILL
  
  implicit none
  
  integer(i4),  parameter  :: ntime=30, ny=15, nx=25, nadd=12

  character(*), parameter  :: fname="netcdf_make_check_test_file"
  character(*), parameter  :: vname_time="time", vname_lat="lat", vname_lon="lon", vname_data="data"
  character(64), dimension(3), parameter  :: waglobalnames = [character(64) :: 'Author', 'Year', 'intentionally_fail']
  ! NetCDF type ids follow the C library constants exposed by mo_netcdf_wrapper.
  logical, dimension(3), parameter  :: wahasatt = [.true., .true., .false.]
  integer(i4), dimension(3), parameter  :: waglobaltype = [2_i4, 4_i4, -1_i4]
  integer(i4), dimension(3), parameter  :: wagloballen = [14_i4, 1_i4, -1_i4]
  character(64), dimension(2), parameter  :: wavarnames = [character(64) :: 'units', 'scaling']
  character(64), parameter :: wavalue = "David Schaefer"
  real(dp), parameter      :: wfvalue = -9999._dp

  type(test_suite) :: suite
  call suite%run('netcdf_attribute_metadata_and_raw_packing', test_netcdf_attribute_metadata_and_raw_packing)
  call suite%run('netcdf_create_new', test_netcdf_create_new)
  call suite%run('netcdf_append', test_netcdf_append)
  call suite%run('netcdf_dump', test_netcdf_dump)
  call suite%run('netcdf_set_fill', test_netcdf_set_fill)
  call suite%run('netcdf_i4_readinto_direct', test_netcdf_i4_readinto_direct)
  call suite%run('netcdf_dimension64_metadata', test_netcdf_dimension64_metadata)
  call suite%run('netcdf_i8_slice_apis', test_netcdf_i8_slice_apis)
  call suite%run('netcdf_noncontiguous_actual_sections', test_netcdf_noncontiguous_actual_sections)
  call suite%finish()

contains

  !> \brief Check raw packed values and attribute metadata.
  subroutine test_netcdf_attribute_metadata_and_raw_packing(test)
    use mo_constants, only: nodata_dp, nodata_i1, nodata_i2, nodata_i4, nodata_i8
    use mo_netcdf_utils, only: discover_input_packing, netcdf_packing, var, convert_cf_integer
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(NcDataset) :: local_nc
    type(NcDimension) :: dim
    type(NcVariable) :: packed_var
    type(netcdf_packing) :: packing
    type(var) :: metadata
    integer(i2) :: codes(3), raw(3)

    codes = [1_i2, 2_i2, -9999_i2]
    local_nc = NcDataset("netcdf_raw_packing.nc", "w")
    dim = local_nc%setDimension("x", 3_i4)
    packed_var = local_nc%setVariable("packed", "i16", [dim])
    call packed_var%setAttribute("scale_factor", 0.25_sp)
    call packed_var%setAttribute("add_offset", 10.0_sp)
    call packed_var%setData(codes)
    call local_nc%close()

    local_nc = NcDataset("netcdf_raw_packing.nc", "r")
    packed_var = local_nc%getVariable("packed")
    call test%assert_equal(trim(packed_var%getAttributeDtype("scale_factor")), "f32")
    call test%assert_equal(packed_var%getAttributeLength("scale_factor"), 1_i4)
    call packed_var%readInto(raw)
    call test%assert_equal(raw, codes, "mo_netcdf data access remains raw")
    metadata = var(name="packed", dtype="i16", scale_factor=2.0_dp, add_offset=-3.0_dp, scale_dtype="f64")
    call discover_input_packing(metadata, packed_var, packing, context="test_netcdf")
    call test%assert_equal(metadata%scale_factor, 0.25_dp)
    call test%assert_equal(metadata%add_offset, 10.0_dp)
    call test%assert_equal(trim(metadata%scale_dtype), "f32")
    call test%assert_equal(convert_cf_integer([1.0_dp, nodata_dp], 0_i1), [1_i1, nodata_i1])
    call test%assert_equal(convert_cf_integer([1.0_dp, nodata_dp], 0_i2), [1_i2, nodata_i2])
    call test%assert_equal(convert_cf_integer([1.0_dp, nodata_dp], 0_i4), [1_i4, nodata_i4])
    call test%assert_equal(convert_cf_integer([1.0_dp, nodata_dp], 0_i8), [1_i8, nodata_i8])
    call local_nc%close()
  end subroutine test_netcdf_attribute_metadata_and_raw_packing

  ! ------------------------------------------
  ! 0. Initialization ...
  ! ------------------------------------------
  !> \brief Generate the reference coordinates and values.
  subroutine make_data(wtime, wlat, wlon, wdata)

    integer(i4), intent(out) :: wtime(ntime+nadd) !< Record time coordinates.
    real(sp), intent(out) :: wlat(nx,ny) !< Grid latitude coordinates.
    real(sp), intent(out) :: wlon(nx,ny) !< Grid longitude coordinates.
    real(dp), intent(out) :: wdata(nx,ny,ntime+nadd) !< Grid values for each time coordinate.
    integer(i4)   ::  i
    
    ! generate some dummy data
    wtime = (/ (i, i = 1, ntime+nadd ) /)
    do i=1, nx
      wlon(i,:) = real(i-0.5_sp,sp)
    end do
    do i=1, ny
      wlat(:,i) = real(i-0.5_sp,sp)
    end do
    do i=1, ntime+nadd
      wdata(:,:,i) = (wlon + wlat) * i
    end do

  end subroutine make_data

  !> \brief Create the fixture with its initial set of time records.
  subroutine write_initial_dataset(path, wtime, wlat, wlon, wdata)
    character(*), intent(in) :: path !< Dataset path.
    integer(i4), intent(in) :: wtime(ntime+nadd) !< Record time coordinates.
    real(sp), intent(in) :: wlat(nx,ny) !< Grid latitude coordinates.
    real(sp), intent(in) :: wlon(nx,ny) !< Grid longitude coordinates.
    real(dp), intent(in) :: wdata(nx,ny,ntime+nadd) !< Grid values for each time coordinate.
    type(NcDataset) :: nc
    type(NcDimension) :: dim_x, dim_y, dim_time
    type(NcVariable) :: var_lon, var_lat, var_time, var_data
    integer(i4) :: i

    ! Create a file
    nc = NcDataset(path, "w")

    ! create dimensions
    dim_x    = nc%setDimension("x",    nx) ! lenght < 0 -> unlimited dimension
    dim_y    = nc%setDimension("y",    ny)
    dim_time = nc%setDimension("time", -1)

    ! create variables
    var_time = nc%setVariable(vname_time, "i32", (/dim_time/))
    var_lat  = nc%setVariable(vname_lat,  "f32", (/dim_x, dim_y/))
    var_lon  = nc%setVariable(vname_lon , "f32", (/dim_x, dim_y/))
    var_data = nc%setVariable(vname_data, "f64", (/dim_x, dim_y, dim_time/))

    ! add some variable attributes
    call var_time%setAttribute("units", "days since 1989-12-31 12:00:00")

    ! add some variable attributes
    call var_data%setAttribute(trim(wavarnames(1)),   "mm/d")
    call var_data%setAttribute(trim(wavarnames(2)), 0.1_dp)

    ! set fill value before any data is written
    call var_data%setFillValue(wfvalue)

    ! write data of static variables
    call var_lat%setData(wlat)
    call var_lon%setData(wlon)

    ! append data within a loop
    do i=1, ntime
      call var_time%setData(wtime(i),     start=(/i/))
      call var_data%setData(wdata(:,:,i), start=(/1,1,i/))
    end do

    ! add global attributes
    call nc%setAttribute(trim(waglobalnames(1)), wavalue)
    call nc%setAttribute(trim(waglobalnames(2)),   2099_i4)

    ! close the file
    call nc%close()
  end subroutine write_initial_dataset

  ! --------------------------------------------
  ! 1. Create a file and dynamically append data
  ! --------------------------------------------
  !> \brief Create a NetCDF dataset and read its data and attributes.
  subroutine test_netcdf_create_new(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), dimension(3)  :: raglobaltype, ragloballen
    logical, dimension(3)  :: rahasatt
    character(64), dimension(:), allocatable  :: raglobalnames, ravarnames
    character(64)            :: ravalue
    type(NcDataset)          :: nc
    type(NcVariable)         :: var_lon, var_lat, var_time, var_data
    integer(i4)              :: wtime(ntime+nadd)
    integer(i4), allocatable :: rtime(:)
    real(sp)                 :: wlat(nx,ny), wlon(nx,ny)
    real(sp),    allocatable :: rlat(:,:), rlon(:,:)
    real(dp)                 :: wdata(nx,ny,ntime+nadd)
    real(dp)                 :: rfvalue
    real(dp),    allocatable :: rdata(:,:,:)

    integer(i4)   ::  i

    call make_data(wtime, wlat, wlon, wdata)
    call write_initial_dataset(fname, wtime, wlat, wlon, wdata)

    ! 1.2. Read the written data
    ! --------------------------

    ! open dataset
    nc = NcDataset(fname,"r")

    ! acces the variable
    var_time = nc%getVariable(vname_time)
    var_lat  = nc%getVariable(vname_lat)
    var_lon  = nc%getVariable(vname_lon)
    var_data = nc%getVariable(vname_data)

    ! read the data
    call var_time%getData(rtime)
    call var_lat%getData(rlat)
    call var_lon%getData(rlon)
    call var_data%getData(rdata)

    ravarnames = var_data%getAttributeNames()

    ! read the fill value
    call var_data%getFillValue(rfvalue)

    ! read a global attribute
    raglobalnames = nc%getAttributeNames()

    rahasatt(1) = nc%hasAttribute(name=waglobalnames(1), xtype=raglobaltype(1), len=ragloballen(1))
    rahasatt(2) = nc%hasAttribute(name=waglobalnames(2), xtype=raglobaltype(2), len=ragloballen(2))
    rahasatt(3) = nc%hasAttribute(name=waglobalnames(3), xtype=raglobaltype(3), len=ragloballen(3))

    call nc%getAttribute(trim(waglobalnames(1)), ravalue)

    ! close dataset
    call nc%close()

    ! 1.3 Check
    ! ---------
    call test%assert_true(allocated(rtime), "rtime allocated")
    if (allocated(rtime)) call test%assert_equal(rtime, wtime(1:ntime))
    call test%assert_true(allocated(rlat), "rlat allocated")
    if (allocated(rlat)) call test%assert_equal(rlat, wlat)
    call test%assert_true(allocated(rlon), "rlon allocated")
    if (allocated(rlon)) call test%assert_equal(rlon, wlon)
    call test%assert_true(allocated(rdata), "rdata allocated")
    if (allocated(rdata)) call test%assert_equal(rdata, wdata(:,:,1:ntime))
    call test%assert_equal(rfvalue, wfvalue)
    call test%assert_equal(ravalue, wavalue)
    call test%assert_greater_equal(size(ravarnames), size(wavarnames), "variable attribute count")
    if (size(ravarnames) >= size(wavarnames)) then
      do i=1, size(wavarnames)
        call test%assert_equal(ravarnames(i), wavarnames(i))
      end do
    end if
    call test%assert_greater_equal(size(raglobalnames), count(wahasatt), "global attribute count")
    do i=1, size(waglobalnames)
      call test%assert_equal(rahasatt(i), wahasatt(i))
      if (rahasatt(i)) then
        if (i <= size(raglobalnames)) call test%assert_equal(raglobalnames(i), waglobalnames(i))
        call test%assert_equal(raglobaltype(i), waglobaltype(i))
        call test%assert_equal(ragloballen(i), wagloballen(i))
      end if
    end do

  end subroutine test_netcdf_create_new

  ! --------------------------------
  ! 2. Append to an existing dataset
  ! --------------------------------
  !> \brief Append records to an unlimited dimension and read the appended data.
  subroutine test_netcdf_append(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), parameter :: append_path = fname // "_append"
    type(NcDataset)          :: nc
    type(NcVariable)         :: var_time, var_data
    integer(i4)              :: wtime(ntime+nadd)
    integer(i4), allocatable :: rtime(:)
    real(sp)                 :: wlat(nx,ny), wlon(nx,ny)
    real(dp)                 :: wdata(nx,ny,ntime+nadd)
    real(dp),    allocatable :: rdata(:,:,:)
  
    integer(i4)   ::  i

    !
    ! 2.1 Write data
    ! --------------
    !
    ! open dataset
    call make_data(wtime, wlat, wlon, wdata)
    call write_initial_dataset(append_path, wtime, wlat, wlon, wdata)
    nc = NcDataset(append_path,"a")

    ! acces variable
    var_time = nc%getVariable(vname_time)
    var_data = nc%getVariable(vname_data)

    ! append data within a loop
    do i=ntime+1, ntime+nadd
      call var_time%setData(wtime(i),     start=(/i/))
      call var_data%setData(wdata(:,:,i), start=(/1,1,i/))
    end do

    ! close dataset
    call nc%close()

    ! 2.2 Read the appended data
    ! ---------------------------
    !
    ! open dataset
    nc = NcDataset(append_path,"r")

    ! acces the variable
    var_time = nc%getVariable(vname_time)
    var_data = nc%getVariable(vname_data)

    ! read the appended chunk of data
    call var_time%getData(rtime, start=(/ntime+1/), cnt=(/nadd/))
    call var_data%getData(rdata, start=(/1,1,ntime+1/), cnt=(/nx,ny,nadd/))

    ! close dataset
    call nc%close()

    ! 2.3 Check
    ! ---------
    call test%assert_true(allocated(rtime), "rtime allocated")
    if (allocated(rtime)) call test%assert_equal(rtime, wtime(ntime+1:ntime+nadd))
    call test%assert_true(allocated(rdata), "rdata allocated")
    if (allocated(rdata)) call test%assert_equal(rdata, wdata(:,:,ntime+1:ntime+nadd))

  end subroutine test_netcdf_append

  ! ----------------------------------
  ! 3. Dump some data - the short form
  ! ----------------------------------
  !> \brief Write and read whole NetCDF variables.
  subroutine test_netcdf_dump(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(*), parameter :: dump_path = fname // "_dump"
    type(NcDataset)          :: nc
    type(NcDimension)        :: dim_time
    type(NcVariable)         :: var_time, var_data
    integer(i4)              :: wtime(ntime+nadd)
    integer(i4), allocatable :: rtime(:)
    real(sp)                 :: wlat(nx,ny), wlon(nx,ny)
    real(dp)                 :: wdata(nx,ny,ntime+nadd)
    real(dp),    allocatable :: rdata(:,:,:)
  
    call make_data(wtime, wlat, wlon, wdata)

    ! 3.1 Write data

    ! Fast dump
    ! open a file
    nc = NcDataset(dump_path, "w")

    ! create variable and dimensions
    var_data = nc%setVariable(vname_data, "f64", (/ &
        nc%setDimension("x", size(wdata,1)),       &
        nc%setDimension("y", size(wdata,2)),       &
        nc%setDimension("time", -1) /)             &
        )

    ! write data
    call var_data%setData(wdata)

    ! close the file
    call nc%close()


    ! Fast dump with additional time dimension
    ! open a file
    nc = NcDataset(dump_path, "w")

    ! create variable and dimensions
    dim_time = nc%setDimension("time", -1)
    var_time = nc%setVariable(vname_time, "i32", (/dim_time/))
    var_data = nc%setVariable(vname_data, "f64", (/ &
        nc%setDimension("x", nx),              &
        nc%setDimension("y", ny),              &
        dim_time /)      &
        )

    ! write data
    call var_time%setData(wtime)
    call var_data%setData(wdata)

    ! close the file
    call nc%close()


    ! 3.2 Read the dumped data
    ! --------------------------
    ! open dataset
    nc = NcDataset(dump_path,"r")

    ! ! acces the variable
    var_time = nc%getVariable(vname_time)
    var_data = nc%getVariable(vname_data)

    ! read the data
    call var_time%getData(rtime)
    call var_data%getData(rdata)

    ! close dataset
    call nc%close()

    ! 3.3 check
    ! ---------
    call test%assert_true(allocated(rtime), "rtime allocated")
    if (allocated(rtime)) call test%assert_equal(rtime, wtime)
    call test%assert_true(allocated(rdata), "rdata allocated")
    if (allocated(rdata)) call test%assert_equal(rdata, wdata)

  end subroutine test_netcdf_dump

  !> \brief Check the initial fill mode when changing it.
  subroutine test_netcdf_set_fill(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(NcDataset)          :: nc

    character(*), parameter :: fill_fname = "netcdf_make_check_test_file_fill_mode"
    integer(i4) :: old_mode

    nc = NcDataset(fill_fname, "w")
    call nc%setFill(NF90_NOFILL, old_mode)
    call test%assert_equal(old_mode, NF90_FILL)
    call nc%close()

  end subroutine test_netcdf_set_fill

  !> \brief Read a four-dimensional integer slice into a caller buffer.
  subroutine test_netcdf_i4_readinto_direct(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(*), parameter :: read_fname = "netcdf_make_check_test_file_i4_readinto"
    integer(i4), parameter :: nx4 = 4_i4, ny4 = 3_i4, nz4 = 2_i4, nt4 = 5_i4
    integer(i4), parameter :: start4(4) = [2_i4, 1_i4, 1_i4, 2_i4]
    integer(i4), parameter :: cnt4(4) = [2_i4, 3_i4, 2_i4, 2_i4]

    type(NcDataset) :: local_nc
    type(NcDimension) :: dim1, dim2, dim3, dim4
    type(NcVariable) :: var_i4
    integer(i4) :: src(nx4, ny4, nz4, nt4)
    integer(i4) :: buf(cnt4(1), cnt4(2), cnt4(3), cnt4(4))
    integer(i4) :: i

    src = reshape([(i, i = 1, size(src))], shape(src))

    local_nc = NcDataset(read_fname, "w")
    dim1 = local_nc%setDimension("x", nx4)
    dim2 = local_nc%setDimension("y", ny4)
    dim3 = local_nc%setDimension("z", nz4)
    dim4 = local_nc%setDimension("t", nt4)
    var_i4 = local_nc%setVariable("data_i4", "i32", (/dim1, dim2, dim3, dim4/))
    call var_i4%setData(src)
    call local_nc%close()

    local_nc = NcDataset(read_fname, "r")
    var_i4 = local_nc%getVariable("data_i4")
    call var_i4%readInto(buf, start = start4, cnt = cnt4)
    call test%assert_equal(buf, (src(2:3, 1:3, 1:2, 2:3)))
    call local_nc%close()

  end subroutine test_netcdf_i4_readinto_direct

  !> \brief Read 64-bit dimension metadata before and after reopening.
  subroutine test_netcdf_dimension64_metadata(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(*), parameter :: read_fname = "netcdf_make_check_test_file_i8_metadata"
    integer(i8), parameter :: big_len = int(huge(0_i4), i8) + 5_i8

    type(NcDataset) :: local_nc
    type(NcDimension) :: dim_big
    type(NcVariable) :: var_big
    integer(i8), allocatable :: shape64(:)

    local_nc = NcDataset(read_fname, "w")
    dim_big = local_nc%setDimension64("big", big_len)
    var_big = local_nc%setVariable("data_big", "i32", (/dim_big/))

    call test%assert_equal(dim_big%getLength64(), big_len)
    shape64 = var_big%getShape64()
    call test%assert_equal(shape64, [big_len])

    call local_nc%close()

    local_nc = NcDataset(read_fname, "r")
    dim_big = local_nc%getDimension("big")
    var_big = local_nc%getVariable("data_big")

    call test%assert_equal(dim_big%getLength64(), big_len)
    shape64 = var_big%getShape64()
    call test%assert_equal(shape64, [big_len])

    call local_nc%close()

  end subroutine test_netcdf_dimension64_metadata

  !> \brief Read and write NetCDF slices with 64-bit indices.
  subroutine test_netcdf_i8_slice_apis(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(*), parameter :: read_fname = "netcdf_make_check_test_file_i8_slices"
    integer(i8), parameter :: start1(1) = [2_i8]
    integer(i8), parameter :: cnt1(1) = [3_i8]
    integer(i8), parameter :: stride1(1) = [2_i8]
    integer(i8), parameter :: start2(2) = [2_i8, 2_i8]
    integer(i8), parameter :: cnt2(2) = [2_i8, 2_i8]
    integer(i8), parameter :: map2(2) = [1_i8, 2_i8]

    type(NcDataset) :: local_nc
    type(NcDimension) :: dim1, dim2
    type(NcVariable) :: var_i4, var_dp
    integer(i4) :: base1(6), slab1(3), out1_buf(3)
    integer(i4), allocatable :: out1(:)
    real(dp) :: base2(4, 3), slab2(2, 2)
    real(dp), allocatable :: out2(:,:)

    base1 = 0_i4
    slab1 = [11_i4, 22_i4, 33_i4]
    base2 = -1.0_dp
    slab2 = reshape([1.5_dp, 2.5_dp, 3.5_dp, 4.5_dp], shape(slab2))

    local_nc = NcDataset(read_fname, "w")
    dim1 = local_nc%setDimension("x", size(base1, 1))
    dim2 = local_nc%setDimension("y", size(base2, 2))
    var_i4 = local_nc%setVariable("data_i4", "i32", (/dim1/))
    var_dp = local_nc%setVariable("data_dp", "f64", (/local_nc%setDimension("x2", size(base2, 1)), dim2/))

    call var_i4%setData(base1)
    call var_i4%setData64(slab1, start = start1, cnt = cnt1, stride = stride1)
    call var_dp%setData(base2)
    call var_dp%setData64(slab2, start = start2, cnt = cnt2, map = map2)
    call local_nc%close()

    local_nc = NcDataset(read_fname, "r")
    var_i4 = local_nc%getVariable("data_i4")
    var_dp = local_nc%getVariable("data_dp")

    call var_i4%getData64(out1, start = start1, cnt = cnt1, stride = stride1)
    call var_i4%readInto64(out1_buf, start = start1, cnt = cnt1, stride = stride1)
    call var_dp%getData64(out2, start = start2, cnt = cnt2, map = map2)

    call test%assert_true(allocated(out1), "out1 allocated")
    if (allocated(out1)) call test%assert_equal(out1, slab1)
    call test%assert_equal(out1_buf, slab1)
    call test%assert_true(allocated(out2), "out2 allocated")
    if (allocated(out2)) call test%assert_equal(out2, slab2)

    call local_nc%close()

  end subroutine test_netcdf_i8_slice_apis

  !> \brief Read and write strided array sections.
  subroutine test_netcdf_noncontiguous_actual_sections(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(*), parameter :: read_fname = "netcdf_make_check_test_file_noncontig"

    type(NcDataset) :: local_nc
    type(NcDimension) :: dim1
    type(NcVariable) :: var_i4
    integer(i4) :: base(6), out(6), expected(3)
    integer(i4) :: i

    base = [(i, i = 1, size(base))]
    expected = base(1:6:2)
    out = -1_i4

    local_nc = NcDataset(read_fname, "w")
    dim1 = local_nc%setDimension("x", size(expected))
    var_i4 = local_nc%setVariable("data_i4", "i32", (/dim1/))
    call var_i4%setData(base(1:6:2))
    call local_nc%close()

    local_nc = NcDataset(read_fname, "r")
    var_i4 = local_nc%getVariable("data_i4")
    call var_i4%readInto(out(1:6:2))

    call test%assert_equal((out(1:6:2)), expected)
    call test%assert_equal((out(2:6:2)), [-1_i4, -1_i4, -1_i4])

    call local_nc%close()

  end subroutine test_netcdf_noncontiguous_actual_sections

end program test_mo_netcdf
