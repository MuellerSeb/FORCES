program test_mo_netcdf_wrapper

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only : i4, i8, dp
  use mo_netcdf_wrapper, only : &
          NCW_CHUNKED, NCW_CLOBBER, NCW_DOUBLE, NCW_EEDGE, NCW_EINVAL, NCW_ERANGE, NCW_ESTRIDE, NCW_ENDIAN_BIG, NCW_ENDIAN_LITTLE, &
          NCW_FILL, NCW_FORMAT_64BIT_OFFSET, NCW_FORMAT_CLASSIC, NCW_FORMAT_NETCDF4, NCW_GLOBAL, NCW_INT, NCW_NETCDF4, &
          NCW_NOERR, NCW_NOWRITE, NCW_64BIT_OFFSET, NCW_WRITE, ncw_abort, ncw_close, ncw_copy_att, ncw_create, &
          ncw_def_dim, ncw_def_grp, ncw_def_var, ncw_def_var_chunking, ncw_def_var_deflate, ncw_def_var_endian, ncw_def_var_fill, &
          ncw_def_var_fletcher32, ncw_del_att, ncw_delete, ncw_enddef, ncw_get_att, ncw_get_var, &
          ncw_get_var64, ncw_inq_dimid, ncw_inq_dimids, ncw_inq_format, ncw_inq_grp_full_ncid, ncw_inq_grp_ncid, &
          ncw_inq_grpname_full, ncw_inq_grpname_len, ncw_inq_grps, ncw_inq_ncid, ncw_inq_path, ncw_inq_var_chunking, &
          ncw_inq_var_deflate, ncw_inq_var_endian, &
          ncw_inq_var_fletcher32, ncw_inq_var_fill, ncw_inquire, ncw_inquire_attribute, ncw_inquire_dimension, ncw_inquire_variable, &
          ncw_open, ncw_put_att, ncw_put_var, ncw_redef, ncw_rename_grp

  implicit none

  character(*), parameter :: fname_netcdf4 = "netcdf_wrapper_format_netcdf4.nc"
  character(*), parameter :: fname_classic = "netcdf_wrapper_format_classic.nc"
  character(*), parameter :: fname_64bit = "netcdf_wrapper_format_64bit.nc"
  character(*), parameter :: fname_redef = "netcdf_wrapper_redef_abort.nc"
  character(*), parameter :: fname_attrs = "netcdf_wrapper_attrs_groups.nc"
  character(*), parameter :: fname_props = "netcdf_wrapper_var_props.nc"
  character(*), parameter :: fname_scalar = "netcdf_wrapper_scalar_var.nc"
  character(*), parameter :: fname_delete = "netcdf_wrapper_delete.nc"
  character(*), parameter :: fname_standalone_props = "netcdf_wrapper_var_standalone_props.nc"
  character(*), parameter :: fname_group_listing = "netcdf_wrapper_group_listing.nc"

  type(test_suite) :: suite
  call suite%run('wrapper_inquire_and_path', test_wrapper_inquire_and_path)
  call suite%run('wrapper_redef_enddef_and_abort', test_wrapper_redef_enddef_and_abort)
  call suite%run('wrapper_define_scalar_variable', test_wrapper_define_scalar_variable)
  call suite%run('wrapper_delete_file', test_wrapper_delete_file)
  call suite%run('wrapper_attribute_and_group_management', test_wrapper_attribute_and_group_management)
  call suite%run('wrapper_group_and_dimension_listing', test_wrapper_group_and_dimension_listing)
  call suite%run('wrapper_variable_property_inquiry', test_wrapper_variable_property_inquiry)
  call suite%run('wrapper_standalone_variable_property_definition', test_wrapper_standalone_variable_property_definition)
  call suite%run('wrapper_slice_validation', test_wrapper_slice_validation)
  call suite%run('wrapper_oversized_slice_vectors', test_wrapper_oversized_slice_vectors)
  call suite%finish()

contains

  !> \brief Check file formats and path inquiry, including truncation.
  subroutine test_wrapper_inquire_and_path(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, format_num, pathlen
    character(512) :: full_path
    character(8) :: short_path

    status = ncw_create(fname_netcdf4, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return

    status = ncw_inq_format(ncid, format_num)
    if (.not. check_status(test, status, "ncw_inq_format", ncid)) return
    call test%assert_equal(format_num, NCW_FORMAT_NETCDF4)

    status = ncw_inquire(ncid, formatNum = format_num)
    if (.not. check_status(test, status, "ncw_inquire", ncid)) return
    call test%assert_equal(format_num, NCW_FORMAT_NETCDF4)

    full_path = ""
    pathlen = len(full_path, kind = i4)
    status = ncw_inq_path(ncid, pathlen, full_path)
    if (.not. check_status(test, status, "ncw_inq_path", ncid)) return
    call test%assert_equal(pathlen, len_trim(fname_netcdf4))
    if (pathlen == len_trim(fname_netcdf4)) then
      call test%assert_equal(full_path(1:pathlen), fname_netcdf4(1:pathlen))
    end if

    short_path = ""
    pathlen = len(short_path, kind = i4)
    status = ncw_inq_path(ncid, pathlen, short_path)
    if (.not. check_status(test, status, "ncw_inq_path", ncid)) return
    call test%assert_equal(pathlen, min(len_trim(fname_netcdf4), len(short_path, kind = i4)))
    if (pathlen == len(short_path)) then
      call test%assert_equal(short_path(1:pathlen), fname_netcdf4(1:pathlen))
    end if

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")

    status = ncw_create(fname_classic, NCW_CLOBBER, ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_inquire(ncid, formatNum = format_num)
    if (.not. check_status(test, status, "ncw_inquire", ncid)) return
    call test%assert_equal(format_num, NCW_FORMAT_CLASSIC)
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")

    status = ncw_create(fname_64bit, ior(NCW_CLOBBER, NCW_64BIT_OFFSET), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_inq_format(ncid, format_num)
    if (.not. check_status(test, status, "ncw_inq_format", ncid)) return
    call test%assert_equal(format_num, NCW_FORMAT_64BIT_OFFSET)
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_inquire_and_path

  !> \brief Check switching definition mode and discarding changes.
  subroutine test_wrapper_redef_enddef_and_abort(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, dimid

    status = ncw_create(fname_redef, NCW_CLOBBER, ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", 4_i4, dimid)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")

    status = ncw_open(fname_redef, NCW_WRITE, ncid)
    if (.not. check_status(test, status, "ncw_open")) return
    status = ncw_redef(ncid)
    if (.not. check_status(test, status, "ncw_redef", ncid)) return
    status = ncw_def_dim(ncid, "y", 7_i4, dimid)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")

    status = ncw_open(fname_redef, NCW_WRITE, ncid)
    if (.not. check_status(test, status, "ncw_open")) return
    status = ncw_redef(ncid)
    if (.not. check_status(test, status, "ncw_redef", ncid)) return
    status = ncw_def_dim(ncid, "z", 9_i4, dimid)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_abort(ncid)
    if (.not. check_status(test, status, "ncw_abort", ncid)) return

    status = ncw_open(fname_redef, NCW_NOWRITE, ncid)
    if (.not. check_status(test, status, "ncw_open")) return
    status = ncw_inq_dimid(ncid, "y", dimid)
    if (.not. check_status(test, status, "ncw_inq_dimid", ncid)) return
    status = ncw_inq_dimid(ncid, "z", dimid)
    call test%assert_true(status /= NCW_NOERR)
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_redef_enddef_and_abort

  !> \brief Check the dimensions of a scalar variable.
  subroutine test_wrapper_define_scalar_variable(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, varid, ndims

    status = ncw_create(fname_scalar, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_var(ncid, "scalar", NCW_DOUBLE, varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_inquire_variable(ncid, varid, ndims = ndims)
    if (.not. check_status(test, status, "ncw_inquire_variable", ncid)) return
    call test%assert_equal(ndims, 0_i4)

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_define_scalar_variable

  !> \brief Delete a dataset and verify that it cannot be reopened.
  subroutine test_wrapper_delete_file(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid

    status = ncw_create(fname_delete, NCW_CLOBBER, ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")

    status = ncw_delete(fname_delete)
    call test%assert_equal(status, NCW_NOERR, "ncw_delete")
    status = ncw_open(fname_delete, NCW_NOWRITE, ncid)
    call test%assert_true(status /= NCW_NOERR, "deleted dataset cannot be opened")
    if (status == NCW_NOERR) call test%assert_equal(ncw_close(ncid), NCW_NOERR, "close unexpected open file")
  end subroutine test_wrapper_delete_file

  !> \brief Copy and delete attributes and rename a group.
  subroutine test_wrapper_attribute_and_group_management(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, dimid, src_varid, dst_varid, grp_old, grp_new
    integer(i4) :: deleted_len
    character(32) :: copied_value

    status = ncw_create(fname_attrs, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", 3_i4, dimid)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_var(ncid, "source", NCW_INT, dimid, src_varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_def_var(ncid, "target", NCW_INT, dimid, dst_varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_put_att(ncid, NCW_GLOBAL, "title", "forces-wrapper")
    if (.not. check_status(test, status, "ncw_put_att", ncid)) return
    status = ncw_put_att(ncid, src_varid, "to_delete", 7_i4)
    if (.not. check_status(test, status, "ncw_put_att", ncid)) return
    status = ncw_def_grp(ncid, "group_old", grp_old)
    if (.not. check_status(test, status, "ncw_def_grp", ncid)) return
    status = ncw_rename_grp(grp_old, "group_new")
    if (.not. check_status(test, status, "ncw_rename_grp", ncid)) return
    status = ncw_copy_att(ncid, NCW_GLOBAL, "title", ncid, dst_varid)
    if (.not. check_status(test, status, "ncw_copy_att", ncid)) return
    status = ncw_del_att(ncid, src_varid, "to_delete")
    if (.not. check_status(test, status, "ncw_del_att", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    copied_value = ""
    status = ncw_get_att(ncid, dst_varid, "title", copied_value)
    if (.not. check_status(test, status, "ncw_get_att", ncid)) return
    call test%assert_equal(trim(copied_value), "forces-wrapper")

    status = ncw_inquire_attribute(ncid, src_varid, "to_delete", len = deleted_len)
    call test%assert_true(status /= NCW_NOERR)

    status = ncw_inq_ncid(ncid, "group_old", grp_new)
    call test%assert_true(status /= NCW_NOERR)
    status = ncw_inq_ncid(ncid, "group_new", grp_new)
    if (.not. check_status(test, status, "ncw_inq_ncid", ncid)) return

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_attribute_and_group_management

  !> \brief List groups and dimensions with and without inheritance.
  subroutine test_wrapper_group_and_dimension_listing(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, grp_left, grp_right, grp_leaf, got_grp
    integer(i4) :: dim_root, dim_local, dimids(4), grpids(4), ndims, ngrps, name_len, i
    character(32) :: full_name, dim_name
    logical :: found_root_dim, found_local_dim

    status = ncw_create(fname_group_listing, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "root_dim", 3_i4, dim_root)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_grp(ncid, "left", grp_left)
    if (.not. check_status(test, status, "ncw_def_grp", ncid)) return
    status = ncw_def_grp(ncid, "right", grp_right)
    if (.not. check_status(test, status, "ncw_def_grp", ncid)) return
    status = ncw_def_grp(grp_left, "leaf", grp_leaf)
    if (.not. check_status(test, status, "ncw_def_grp", ncid)) return
    status = ncw_def_dim(grp_left, "local_dim", 4_i4, dim_local)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_inq_grps(ncid, ngrps, grpids)
    if (.not. check_status(test, status, "ncw_inq_grps", ncid)) return
    call test%assert_equal(ngrps, 2_i4)
    if (ngrps == 2_i4) then
      call test%assert_equal(grpids(1), grp_left)
      call test%assert_equal(grpids(2), grp_right)
    end if

    status = ncw_inq_grps(grp_left, ngrps, grpids)
    if (.not. check_status(test, status, "ncw_inq_grps", ncid)) return
    call test%assert_equal(ngrps, 1_i4)
    if (ngrps == 1_i4) call test%assert_equal(grpids(1), grp_leaf)

    status = ncw_inq_grp_ncid(ncid, "left", got_grp)
    if (.not. check_status(test, status, "ncw_inq_grp_ncid", ncid)) return
    call test%assert_equal(got_grp, grp_left)
    status = ncw_inq_grp_full_ncid(ncid, "/left/leaf", got_grp)
    if (.not. check_status(test, status, "ncw_inq_grp_full_ncid", ncid)) return
    call test%assert_equal(got_grp, grp_leaf)

    status = ncw_inq_grpname_len(grp_leaf, name_len)
    if (.not. check_status(test, status, "ncw_inq_grpname_len", ncid)) return
    call test%assert_equal(name_len, len_trim("/left/leaf"))
    full_name = ""
    status = ncw_inq_grpname_full(grp_leaf, name_len, full_name)
    if (.not. check_status(test, status, "ncw_inq_grpname_full", ncid)) return
    if (name_len == len("/left/leaf")) then
      call test%assert_equal(full_name(1:name_len), "/left/leaf")
    end if

    status = ncw_inq_dimids(grp_left, ndims, dimids, 0_i4)
    if (.not. check_status(test, status, "ncw_inq_dimids", ncid)) return
    call test%assert_equal(ndims, 1_i4)
    if (ndims == 1_i4) then
      dim_name = ""
      status = ncw_inquire_dimension(grp_left, dimids(1), name = dim_name)
      if (.not. check_status(test, status, "ncw_inquire_dimension", ncid)) return
      call test%assert_equal(trim(dim_name), "local_dim")
    end if

    status = ncw_inq_dimids(grp_left, ndims, dimids, 1_i4)
    if (.not. check_status(test, status, "ncw_inq_dimids", ncid)) return
    call test%assert_equal(ndims, 2_i4)
    if (ndims == 2_i4) then
      found_root_dim = .false.
      found_local_dim = .false.
      do i = 1, ndims
        dim_name = ""
        status = ncw_inquire_dimension(grp_left, dimids(i), name = dim_name)
        if (.not. check_status(test, status, "ncw_inquire_dimension", ncid)) return
        found_root_dim = found_root_dim .or. trim(dim_name) == "root_dim"
        found_local_dim = found_local_dim .or. trim(dim_name) == "local_dim"
      end do
      call test%assert_true(found_root_dim)
      call test%assert_true(found_local_dim)
    end if

    status = ncw_inq_dimids(grp_left, ndims, dimids(1:1), 1_i4)
    call test%assert_equal(status, NCW_EINVAL)

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_group_and_dimension_listing

  !> \brief Read variable storage, compression, and fill properties.
  subroutine test_wrapper_variable_property_inquiry(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, dimids(2), dimid_x, dimid_y, varid
    integer(i4) :: storage, chunksizes(2), shuffle_i, deflate_i, deflate_level
    integer(i4) :: fletcher_i, endianness, no_fill
    integer(i4) :: inq_chunks(2), inq_level, inq_endian, inq_cache_size, inq_cache_nelems, inq_cache_preemption, ndims
    logical :: contiguous, shuffle, fletcher32
    real(dp) :: fill_value, fill_in

    fill_in = -1234.5_dp
    status = ncw_create(fname_props, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", 10_i4, dimid_x)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_dim(ncid, "y", 6_i4, dimid_y)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    dimids = [dimid_x, dimid_y]
    status = ncw_def_var(ncid, "data", NCW_DOUBLE, dimids, varid, chunksizes = [4_i4, 2_i4], deflate_level = 3_i4, shuffle = .true., &
            fletcher32 = .true., endianness = NCW_ENDIAN_LITTLE, cache_size = 8192_i4, cache_nelems = 64_i4, cache_preemption = 60_i4)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_def_var_fill(ncid, varid, NCW_FILL, fill_in)
    if (.not. check_status(test, status, "ncw_def_var_fill", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_inq_var_chunking(ncid, varid, storage, chunksizes)
    if (.not. check_status(test, status, "ncw_inq_var_chunking", ncid)) return
    call test%assert_equal(storage, NCW_CHUNKED)
    call test%assert_equal(chunksizes, [4_i4, 2_i4])

    status = ncw_inq_var_deflate(ncid, varid, shuffle_i, deflate_i, deflate_level)
    if (.not. check_status(test, status, "ncw_inq_var_deflate", ncid)) return
    call test%assert_equal(shuffle_i, 1_i4)
    call test%assert_equal(deflate_i, 1_i4)
    call test%assert_equal(deflate_level, 3_i4)

    status = ncw_inq_var_fletcher32(ncid, varid, fletcher_i)
    if (.not. check_status(test, status, "ncw_inq_var_fletcher32", ncid)) return
    call test%assert_equal(fletcher_i, 1_i4)

    status = ncw_inq_var_endian(ncid, varid, endianness)
    if (.not. check_status(test, status, "ncw_inq_var_endian", ncid)) return
    call test%assert_equal(endianness, NCW_ENDIAN_LITTLE)

    status = ncw_inq_var_fill(ncid, varid, no_fill, fill_value)
    if (.not. check_status(test, status, "ncw_inq_var_fill", ncid)) return
    call test%assert_equal(no_fill, NCW_FILL)
    call test%assert_equal(fill_value, fill_in)

    status = ncw_inquire_variable(ncid, varid, ndims = ndims, contiguous = contiguous, chunksizes = inq_chunks, deflate_level = inq_level, &
            shuffle = shuffle, fletcher32 = fletcher32, endianness = inq_endian, cache_size = inq_cache_size, &
            cache_nelems = inq_cache_nelems, cache_preemption = inq_cache_preemption)
    if (.not. check_status(test, status, "ncw_inquire_variable", ncid)) return
    call test%assert_equal(ndims, 2_i4)
    call test%assert_false(contiguous)
    call test%assert_equal(inq_chunks, [4_i4, 2_i4])
    call test%assert_equal(inq_level, 3_i4)
    call test%assert_true(shuffle)
    call test%assert_true(fletcher32)
    call test%assert_equal(inq_endian, NCW_ENDIAN_LITTLE)
    call test%assert_equal(inq_cache_size, 8192_i4)
    call test%assert_equal(inq_cache_nelems, 64_i4)
    call test%assert_equal(inq_cache_preemption, 60_i4)

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_variable_property_inquiry

  !> \brief Set chunking, compression, checksums, and byte order.
  subroutine test_wrapper_standalone_variable_property_definition(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: status, ncid, dimids(2), varid
    integer(i4) :: storage, chunksizes(2), shuffle_i, deflate_i, deflate_level
    integer(i4) :: fletcher_i, endianness

    status = ncw_create(fname_standalone_props, ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", 10_i4, dimids(1))
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_dim(ncid, "y", 6_i4, dimids(2))
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_var(ncid, "data", NCW_DOUBLE, dimids, varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return

    status = ncw_def_var_chunking(ncid, varid, NCW_CHUNKED, [5_i4])
    call test%assert_equal(status, NCW_EINVAL)
    status = ncw_def_var_chunking(ncid, varid, NCW_CHUNKED, [5_i4, 3_i4])
    if (.not. check_status(test, status, "ncw_def_var_chunking", ncid)) return
    status = ncw_def_var_deflate(ncid, varid, 1_i4, 1_i4, 2_i4)
    if (.not. check_status(test, status, "ncw_def_var_deflate", ncid)) return
    status = ncw_def_var_fletcher32(ncid, varid, 1_i4)
    if (.not. check_status(test, status, "ncw_def_var_fletcher32", ncid)) return
    status = ncw_def_var_endian(ncid, varid, NCW_ENDIAN_BIG)
    if (.not. check_status(test, status, "ncw_def_var_endian", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_inq_var_chunking(ncid, varid, storage, chunksizes)
    if (.not. check_status(test, status, "ncw_inq_var_chunking", ncid)) return
    call test%assert_equal(storage, NCW_CHUNKED)
    call test%assert_equal(chunksizes, [5_i4, 3_i4])

    status = ncw_inq_var_deflate(ncid, varid, shuffle_i, deflate_i, deflate_level)
    if (.not. check_status(test, status, "ncw_inq_var_deflate", ncid)) return
    call test%assert_equal(shuffle_i, 1_i4)
    call test%assert_equal(deflate_i, 1_i4)
    call test%assert_equal(deflate_level, 2_i4)

    status = ncw_inq_var_fletcher32(ncid, varid, fletcher_i)
    if (.not. check_status(test, status, "ncw_inq_var_fletcher32", ncid)) return
    call test%assert_equal(fletcher_i, 1_i4)

    status = ncw_inq_var_endian(ncid, varid, endianness)
    if (.not. check_status(test, status, "ncw_inq_var_endian", ncid)) return
    call test%assert_equal(endianness, NCW_ENDIAN_BIG)

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_standalone_variable_property_definition

  !> \brief Reject invalid coordinates, counts, and strides.
  subroutine test_wrapper_slice_validation(test)
    use, intrinsic :: iso_c_binding, only : c_ptrdiff_t, c_size_t
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4) :: status, ncid, dimid, varid
    integer(i4) :: write_buf(2), read_buf(2)
    integer(i8) :: bad_value(1)

    write_buf = [10_i4, 20_i4]
    read_buf = -1_i4

    status = ncw_create("netcdf_wrapper_slice_validation.nc", ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", 4_i4, dimid)
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_var(ncid, "data", NCW_INT, dimid, varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_put_var(ncid, varid, write_buf, start = [1_i4], cnt = [3_i4])
    call test%assert_equal(status, NCW_EEDGE)

    status = ncw_put_var(ncid, varid, write_buf, start = [0_i4], cnt = [2_i4])
    call test%assert_equal(status, NCW_EINVAL)

    status = ncw_get_var(ncid, varid, read_buf, start = [1_i4], cnt = [2_i4], stride = [0_i4])
    call test%assert_equal(status, NCW_ESTRIDE)

    if (int(storage_size(0_c_size_t), i4) < int(storage_size(0_i8), i4)) then
      bad_value = [huge(0_i8)]
      status = ncw_get_var64(ncid, varid, read_buf, cnt = bad_value)
      call test%assert_equal(status, NCW_ERANGE)
    else if (int(storage_size(0_c_ptrdiff_t), i4) < int(storage_size(0_i8), i4)) then
      bad_value = [huge(0_i8)]
      status = ncw_get_var64(ncid, varid, read_buf, stride = bad_value)
      call test%assert_equal(status, NCW_ERANGE)
    else
      call test%assert_true(.true.)
    end if

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_slice_validation

  !> \brief Accept trailing singleton slice dimensions and reject invalid entries.
  subroutine test_wrapper_oversized_slice_vectors(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: nx = 4_i4, ny = 3_i4, nz = 2_i4
    integer(i4), parameter :: start_full(5) = [1_i4, 1_i4, 1_i4, 1_i4, 1_i4]
    integer(i4), parameter :: cnt_full(5) = [nx, ny, nz, 1_i4, 1_i4]
    integer(i4), parameter :: start_slab(5) = [1_i4, 1_i4, 2_i4, 1_i4, 1_i4]
    integer(i4), parameter :: cnt_slab(5) = [nx, ny, 1_i4, 1_i4, 1_i4]

    integer(i4) :: status, ncid, dimids(3), varid
    integer(i4) :: base(nx, ny, nz), full_read(nx, ny, nz)
    integer(i4) :: slab(nx, ny), slab_read(nx, ny)
    integer(i4) :: i

    base = reshape([(i, i = 1, size(base))], shape(base))
    slab = 1000_i4 + reshape([(i, i = 1, size(slab))], shape(slab))
    full_read = -1_i4
    slab_read = -1_i4

    status = ncw_create("netcdf_wrapper_oversized_slices.nc", ior(NCW_CLOBBER, NCW_NETCDF4), ncid)
    if (.not. check_status(test, status, "ncw_create")) return
    status = ncw_def_dim(ncid, "x", nx, dimids(1))
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_dim(ncid, "y", ny, dimids(2))
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_dim(ncid, "z", nz, dimids(3))
    if (.not. check_status(test, status, "ncw_def_dim", ncid)) return
    status = ncw_def_var(ncid, "data", NCW_INT, dimids, varid)
    if (.not. check_status(test, status, "ncw_def_var", ncid)) return
    status = ncw_enddef(ncid)
    if (.not. check_status(test, status, "ncw_enddef", ncid)) return

    status = ncw_put_var(ncid, varid, base, start = start_full, cnt = cnt_full)
    if (.not. check_status(test, status, "ncw_put_var", ncid)) return
    status = ncw_get_var(ncid, varid, full_read, start = start_full, cnt = cnt_full)
    if (.not. check_status(test, status, "ncw_get_var", ncid)) return
    call test%assert_equal(full_read, base)

    status = ncw_put_var(ncid, varid, slab, start = start_slab, cnt = cnt_slab)
    if (.not. check_status(test, status, "ncw_put_var", ncid)) return
    status = ncw_get_var(ncid, varid, slab_read, start = start_slab, cnt = cnt_slab)
    if (.not. check_status(test, status, "ncw_get_var", ncid)) return
    call test%assert_equal(slab_read, slab)

    status = ncw_get_var(ncid, varid, full_read, start = [1_i4, 1_i4, 1_i4, 0_i4, 1_i4], cnt = cnt_full)
    call test%assert_equal(status, NCW_EINVAL)
    status = ncw_get_var(ncid, varid, full_read, start = start_full, cnt = [nx, ny, nz, 2_i4, 1_i4])
    call test%assert_equal(status, NCW_EEDGE)
    status = ncw_get_var(ncid, varid, full_read, start = start_full, cnt = cnt_full, &
            stride = [1_i4, 1_i4, 1_i4, 2_i4, 1_i4])
    call test%assert_equal(status, NCW_ESTRIDE)

    status = ncw_close(ncid)
    call test%assert_equal(status, NCW_NOERR, "ncw_close")
  end subroutine test_wrapper_oversized_slice_vectors

  !> \brief Check a required operation and close the fixture if it fails.
  logical function check_status(test, status, operation, ncid) result(succeeded)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), intent(in) :: status !< Status returned by the required operation.
    character(*), intent(in) :: operation !< Name of the required operation.
    integer(i4), optional, intent(in) :: ncid !< Open dataset to close after a failure.

    call test%assert_equal(status, NCW_NOERR, operation)
    succeeded = status == NCW_NOERR
    if (succeeded) return
    if (present(ncid)) call test%assert_equal(ncw_close(ncid), NCW_NOERR, "close after " // operation)
  end function check_status

end program test_mo_netcdf_wrapper
