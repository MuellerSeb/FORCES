program test_mo_grid
  use mo_unittest, only: test_case, test_suite
  use mo_grid, only: grid_t, data_t, cartesian, spherical, top_down, bottom_up, area_full, area_count, &
    dist_latlon, is_z_axis, write_ascii_grid, read_ascii_grid, data_from_var
  use mo_spatial_index, only: spatial_index_t
  use mo_kind, only: i1, i2, i4, i8, sp, dp
  use mo_netcdf, only: NcDataset, NcVariable, NcDimension
  use mo_constants, only: nodata_dp, nodata_sp, nodata_i1, nodata_i2, nodata_i4, nodata_i8, RadiusEarth_dp, deg2rad_dp
  use mo_utils, only: flip, flipped
  use mo_grid_helper, only: connected_mask
  implicit none

  type(test_suite) :: suite
  call suite%run('integer_offset_helpers', test_integer_offset_helpers)
  call suite%run('offset_derivation', test_offset_derivation)
  call suite%run('mask_extent', test_mask_extent)
  call suite%run('derivation_rectangles', test_derivation_rectangles)
  call suite%run('periodic_derivation_rectangles', test_periodic_derivation_rectangles)
  call suite%run('derivation_crop_aux', test_derivation_crop_aux)
  call suite%run('derivation_padded_origins', test_derivation_padded_origins)
  call suite%run('offset_aux_directions', test_offset_aux_directions)
  call suite%run('grid', test_grid)
  call suite%run('axes_and_extent', test_axes_and_extent)
  call suite%run('mask_ids_and_pack', test_mask_ids_and_pack)
  call suite%run('border_mask', test_border_mask)
  call suite%run('connected_mask', test_connected_mask)
  call suite%run('polygon_mask', test_polygon_mask)
  call suite%run('copy_to', test_copy_to)
  call suite%run('fill_ids', test_fill_ids)
  call suite%run('gen_id_map', test_gen_id_map)
  call suite%run('area_and_periodicity', test_area_and_periodicity)
  call suite%run('is_matching', test_is_matching)
  call suite%run('gap_masks', test_gap_masks)
  call suite%run('closest_cell_and_distance', test_closest_cell_and_distance)
  call suite%run('closest_cell_exact_cartesian_batch', test_closest_cell_exact_cartesian_batch)
  call suite%run('closest_cell_exact_sparse_rows', test_closest_cell_exact_sparse_rows)
  call suite%run('closest_cell_exact_spherical', test_closest_cell_exact_spherical)
  call suite%run('closest_cell_regular_cartesian_boundaries', test_closest_cell_regular_cartesian_boundaries)
  call suite%run('closest_cell_regular_spherical_boundaries', test_closest_cell_regular_spherical_boundaries)
  call suite%run('closest_cell_regular_periodic_sparse', test_closest_cell_regular_periodic_sparse)
  call suite%run('closest_cell_regular_spherical_reference', test_closest_cell_regular_spherical_reference)
  call suite%run('closest_cell_exact_aux_batch', test_closest_cell_exact_aux_batch)
  call suite%run('closest_cell_exact_wide_grid', test_closest_cell_exact_wide_grid)
  call suite%run('build_spatial_index', test_build_spatial_index)
  call suite%run('in_cell', test_in_cell)
  call suite%run('closest_cell_by_axes', test_closest_cell_by_axes)
  call suite%run('closest_cell_by_axes_boundaries', test_closest_cell_by_axes_boundaries)
  call suite%run('closest_cell_by_axes_top_down', test_closest_cell_by_axes_top_down)
  call suite%run('closest_cell_by_axes_spherical', test_closest_cell_by_axes_spherical)
  call suite%run('closest_cell_by_axes_wide_grid', test_closest_cell_by_axes_wide_grid)
  call suite%run('aux_vertices_and_bounds', test_aux_vertices_and_bounds)
  call suite%run('data_container_move_and_deallocate', test_data_container_move_and_deallocate)
  call suite%run('gen_grid_variants', test_gen_grid_variants)
  call suite%run('pack_unpack_variants', test_pack_unpack_variants)
  call suite%run('upscale_and_file_io', test_upscale_and_file_io)
  call suite%run('periodic_and_cover_checks', test_periodic_and_cover_checks)
  call suite%run('ascii_roundtrip', test_ascii_roundtrip)
  call suite%run('netcdf_helpers', test_netcdf_helpers)
  call suite%run('grid_destroy', test_grid_destroy)
  call suite%finish()

contains
  !> \brief Check integer offset helpers.
  subroutine test_integer_offset_helpers(test)
    use mo_grid_helper, only: check_offset, coarse_ij, id_bounds, calculate_coarse_extent
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4) :: shift(2), fd, cd, fj, cj, ci, xl, xu, yl, yu, nx, ny
    real(dp) :: xll, yll, h

    call check_offset([100.0_dp, 200.0_dp], [97.0_dp, 205.0_dp], 1.0_dp, shift)
    call test%assert_equal(shift, [-3_i4, 5_i4])
    call check_offset([0.0_dp, 0.0_dp], [2.0_dp + 1.e-8_dp, -1.0_dp], 1.0_dp, shift)
    call test%assert_equal(shift, [2_i4, -1_i4])
    call check_offset([0.0_dp, 0.0_dp], &
      [real(huge(0_i4), dp), -real(huge(0_i4), dp) - 1.0_dp], 1.0_dp, shift)
    call test%assert_equal(shift, [huge(0_i4), -huge(0_i4) - 1_i4])
    ! Values just beyond the endpoints can still round to a representable offset.
    call check_offset([0.0_dp, 0.0_dp], &
      [real(huge(0_i4), dp) + 0.25_dp, -real(huge(0_i4), dp) - 1.25_dp], 1.0_dp, shift, tol=0.25_dp)
    call test%assert_equal(shift, [huge(0_i4), -huge(0_i4) - 1_i4])
    do fd = top_down, bottom_up
      do cd = top_down, bottom_up
        fj = 6_i4
        if (fd == top_down) fj = 1_i4
        call coarse_ij(4_i4, 5_i4, fj, fd, 6_i4, cd, 2_i4, ci, cj, [-1_i4, -2_i4])
        call test%assert_equal(ci, 2_i4)
        call test%assert_equal(cj, merge(2_i4, 1_i4, cd == bottom_up))
        cj = merge(1_i4, 2_i4, cd == bottom_up)
        call id_bounds(4_i4, 1_i4, cj, cd, 2_i4, fd, 5_i4, 6_i4, xl, xu, yl, yu, [-1_i4, -2_i4])
        call test%assert_equal([xl, xu], [1_i4, 3_i4])
        if (fd == bottom_up) then
          call test%assert_equal([yl, yu], [1_i4, 2_i4])
        else
          call test%assert_equal([yl, yu], [5_i4, 6_i4])
        end if
      end do
    end do
    call coarse_ij(4_i4, 2_i4, 1_i4, bottom_up, 1_i4, bottom_up, 1_i4, ci, cj, [2_i4, 0_i4])
    call test%assert_equal(ci, 0_i4, 'negative coordinates require floor division')
    call id_bounds(4_i4, 5_i4, 1_i4, bottom_up, 2_i4, bottom_up, 5_i4, 6_i4, xl, xu, yl, yu, [-1_i4, -2_i4])
    call test%assert_equal([xl, xu, yl, yu], [1_i4, 0_i4, 1_i4, 0_i4])
    call id_bounds(huge(0_i4), huge(0_i4), 1_i4, bottom_up, 1_i4, bottom_up, &
                   5_i4, 6_i4, xl, xu, yl, yu, [huge(0_i4), 0_i4])
    call test%assert_equal([xl, xu, yl, yu], [1_i4, 0_i4, 1_i4, 0_i4])
    call calculate_coarse_extent(5_i4, 6_i4, 0.0_dp, 0.0_dp, 1.0_dp, 4.0_dp, &
                                 nx, ny, xll, yll, h, llcorner=[-1.0_dp,-2.0_dp])
    call test%assert_equal([nx, ny], [2_i4, 2_i4])
    call test%assert_close([xll, yll, h], [-1.0_dp, -2.0_dp, 4.0_dp], 1.e-12_dp)
  end subroutine test_integer_offset_helpers

  !> \brief Check offset derivation.
  subroutine test_offset_derivation(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: fine, coarse, plain, masked, refined, empty
    integer(i4) :: d, i, j, jb, dims(2)
    real(dp) :: corner(2)
    logical :: mask(5,5)

    do d = top_down, bottom_up
      call fine%init(5_i4, 4_i4, xllcorner=100.0_dp, yllcorner=200.0_dp, cellsize=1.0_dp, y_direction=d)
      allocate(fine%lon(5,4), fine%lat(5,4))
      do j = 1_i4, 4_i4
        fine%lat(:,j) = fine%y_center(j)
        do i = 1_i4, 5_i4
          fine%lon(i,j) = fine%x_center(i)
        end do
      end do
      coarse = fine%derive_grid(upscaling_factor=3_i4, llcorner=[99.0_dp,198.0_dp])
      call test%assert_equal([coarse%nx, coarse%ny], [2_i4, 2_i4])
      call test%assert_equal(fine%get_offset(coarse), [-1_i4, -2_i4])
      call test%assert_close(coarse%total_area(), fine%total_area(), 1.e-12_dp)
      call test%assert_close(coarse%lon(:,1), [101.0_dp, 103.5_dp], 1.e-12_dp)
      jb = merge(1_i4, 2_i4, d == bottom_up)
      call test%assert_close(coarse%lat(1,jb), 200.5_dp, 1.e-12_dp)
      call test%assert_close(coarse%lat(1,3_i4-jb), 202.5_dp, 1.e-12_dp)
      coarse = fine%derive_coarse_grid(3.0_dp, llcorner=[99.0_dp,198.0_dp], area_method=area_count)
      call test%assert_close(coarse%total_area(), fine%total_area(), 1.e-12_dp)
      coarse = fine%derive_coarse_grid(3.0_dp, llcorner=[99.0_dp,198.0_dp], area_method=area_full)
      call test%assert_close(coarse%total_area(), 36.0_dp, 1.e-12_dp)
      plain = fine%derive_coarse_grid(3.0_dp)
      call test%assert_close([plain%xllcorner, plain%yllcorner], [100.0_dp, 200.0_dp], 1.e-12_dp)
      call test%assert_close(plain%total_area(), fine%total_area(), 1.e-12_dp)

      mask = .false.
      do j = 2_i4, 3_i4
        jb = merge(j, 6_i4-j, d == bottom_up)
        mask(2:3,jb) = .true.
      end do
      call masked%init(5_i4, 5_i4, cellsize=2.0_dp, mask=mask, y_direction=d)
      allocate(masked%lon(5,5), masked%lat(5,5))
      do j = 1_i4, 5_i4
        masked%lat(:,j) = masked%y_center(j)
        do i = 1_i4, 5_i4
          masked%lon(i,j) = masked%x_center(i)
        end do
      end do
      plain = masked%derive_fine_grid(1.0_dp)
      call test%assert_equal([plain%nx, plain%ny], [10_i4, 10_i4], 'default derivation preserves source extent')
      call masked%mask_extent(1.0_dp, dims, llcorner=corner)
      refined = masked%derive_grid(downscaling_factor=2_i4, llcorner=corner, dims=dims)
      call test%assert_equal([refined%nx, refined%ny], [4_i4, 4_i4])
      call test%assert_close([refined%xllcorner, refined%yllcorner], [2.0_dp, 2.0_dp], 1.e-12_dp)
      call test%assert_true(all(refined%mask))
      call test%assert_close(refined%total_area(), masked%total_area(), 1.e-12_dp)
      call test%assert_close(refined%lon(:,1), [2.5_dp, 3.5_dp, 4.5_dp, 5.5_dp], 1.e-12_dp)
      jb = merge(1_i4, 4_i4, d == bottom_up)
      call test%assert_close(refined%lat(1,jb), 2.5_dp, 1.e-12_dp)
      call masked%mask_extent(4.0_dp, dims, llcorner=corner)
      coarse = masked%derive_coarse_grid(4.0_dp, llcorner=corner, dims=dims)
      call test%assert_equal([coarse%nx, coarse%ny], [1_i4, 1_i4])
      call test%assert_close([coarse%xllcorner, coarse%yllcorner], [2.0_dp, 2.0_dp], 1.e-12_dp)
      call test%assert_close(coarse%total_area(), masked%total_area(), 1.e-12_dp)
    end do

    call empty%init(3_i4, 2_i4, cellsize=2.0_dp, mask=reshape([(.false., i=1,6)], [3,2]))
    call empty%mask_extent(4.0_dp, dims)
    coarse = empty%derive_coarse_grid(4.0_dp, dims=dims)
    call test%assert_equal([coarse%nx, coarse%ny], [2_i4, 1_i4])
    call test%assert_equal(coarse%ncells, 0_i8)
    call empty%mask_extent(1.0_dp, dims)
    refined = empty%derive_fine_grid(1.0_dp, dims=dims)
    call test%assert_equal([refined%nx, refined%ny], [6_i4, 4_i4])
    call test%assert_equal(refined%ncells, 0_i8)
  end subroutine test_offset_derivation

  !> \brief Check mask extent.
  subroutine test_mask_extent(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, target
    integer(i4) :: direction, mode, i, j, dims(2), expected_auto(2,4), expected_source(2,4), expected_fixed(2,4)
    real(dp) :: resolutions(4), corner(2)
    logical :: mask(6,5)

    resolutions = [1.0_dp, 2.0_dp, 4.0_dp, 6.0_dp]
    ! Source bounds: (100,200)-(112,210); mask bounds: (102,202)-(112,210).
    expected_auto = reshape([10_i4,8_i4, 5_i4,4_i4, 3_i4,2_i4, 2_i4,2_i4], [2,4])
    expected_source = reshape([12_i4,10_i4, 6_i4,5_i4, 3_i4,3_i4, 2_i4,2_i4], [2,4])
    expected_fixed = reshape([14_i4,12_i4, 7_i4,6_i4, 4_i4,3_i4, 3_i4,2_i4], [2,4])
    do direction = top_down, bottom_up
      mask = .false.
      j = merge(2_i4, 4_i4, direction == bottom_up)
      mask(2,j) = .true.
      j = merge(5_i4, 1_i4, direction == bottom_up)
      mask(6,j) = .true.
      call source%init(6_i4, 5_i4, xllcorner=100.0_dp, yllcorner=200.0_dp, cellsize=2.0_dp, &
                       mask=mask, y_direction=direction)
      allocate(source%lon(6,5), source%lat(6,5))
      do j = 1_i4, 5_i4
        source%lat(:,j) = source%y_center(j)
        do i = 1_i4, 6_i4
          source%lon(i,j) = source%x_center(i)
        end do
      end do
      do mode = 1_i4, 4_i4
        call source%mask_extent(resolutions(mode), dims)
        call test%assert_equal(dims, expected_source(:,mode), 'without optional corners keep the source origin')
        call source%mask_extent(resolutions(mode), dims, llcorner=corner)
        call test%assert_close(corner, [102.0_dp,202.0_dp], 1.e-12_dp, 'use the exact geographic mask bbox corner')
        call test%assert_equal(dims, expected_auto(:,mode))
        target = source%derive_grid(target_resolution=resolutions(mode), dims=dims, llcorner=corner)
        call test%assert_close(target%total_area(), 8.0_dp, 1.e-12_dp, 'automatic mask sizing retains all active source cells')
        call test%assert_true(target%has_aux_coords(), &
          'automatic mask sizing supports auxiliary estimation including partial edges')
        if (mode == 3_i4) then
          call test%assert_close(target%lon(3,1), 111.0_dp, 1.e-12_dp, 'partial edge coordinates use available source cells')
        end if
        call source%mask_extent(resolutions(mode), dims, origin=[98.0_dp,198.0_dp])
        call test%assert_equal(dims, expected_fixed(:,mode))
        corner = 0.0_dp
        call source%mask_extent(resolutions(mode), dims, llcorner=corner, origin=[98.0_dp,198.0_dp])
        call test%assert_close(corner, [98.0_dp,198.0_dp], 1.e-12_dp, 'an explicit origin overrides bbox estimation')
        call test%assert_equal(dims, expected_fixed(:,mode))
      end do
      ! Alignment tolerance is expressed in fine cells, consistently with grid derivation.
      call source%mask_extent(4.0_dp, dims, origin=[102.00001_dp,202.0_dp], tol=1.e-4_dp)
      call test%assert_equal(dims, [3_i4,2_i4])

      ! With inactive upper/right borders, helper sizing differs from default full-grid derivation.
      mask = .false.
      j = merge(2_i4, 4_i4, direction == bottom_up)
      mask(2,j) = .true.
      mask(4,3) = .true.
      call source%init(6_i4, 5_i4, xllcorner=100.0_dp, yllcorner=200.0_dp, cellsize=2.0_dp, &
                       mask=mask, y_direction=direction)
      call source%mask_extent(2.0_dp, dims)
      call test%assert_equal(dims, [4_i4,3_i4], 'default helper origin retains inactive lower/left borders only')
      target = source%derive_coarse_grid(2.0_dp)
      call test%assert_equal([target%nx,target%ny], [6_i4,5_i4], 'derivation without dims always covers the full source')
      call source%mask_extent(2.0_dp, dims, llcorner=corner)
      call test%assert_close(corner, [102.0_dp,202.0_dp], 1.e-12_dp)
      call test%assert_equal(dims, [3_i4,2_i4])

      mask = .false.
      call source%init(6_i4, 5_i4, xllcorner=100.0_dp, yllcorner=200.0_dp, cellsize=2.0_dp, &
                       mask=mask, y_direction=direction)
      do mode = 1_i4, 4_i4
        call source%mask_extent(resolutions(mode), dims)
        call test%assert_equal(dims, expected_source(:,mode))
        call source%mask_extent(resolutions(mode), dims, llcorner=corner)
        call test%assert_close(corner, [100.0_dp,200.0_dp], 1.e-12_dp, 'empty mask uses the full source corner')
        call test%assert_equal(dims, expected_source(:,mode))
        call source%mask_extent(resolutions(mode), dims, origin=[98.0_dp,198.0_dp])
        call test%assert_equal(dims, expected_fixed(:,mode))
        call source%mask_extent(resolutions(mode), dims, llcorner=corner, origin=[98.0_dp,198.0_dp])
        call test%assert_close(corner, [98.0_dp,198.0_dp], 1.e-12_dp)
        call test%assert_equal(dims, expected_fixed(:,mode))
      end do
    end do
  end subroutine test_mask_extent

  !> \brief Check derivation rectangles.
  subroutine test_derivation_rectangles(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, target
    integer(i4) :: direction, mode, i, j, si, sj, source_j
    real(dp) :: resolution, x0, y0, sx0, sy0, overlap
    logical :: mask(4,3), expected_mask(20,18)
    real(dp) :: expected_area(20,18)

    do direction = top_down, bottom_up
      mask = .false.
      do j = 1_i4, 3_i4
        source_j = merge(j, 4_i4-j, direction == bottom_up)
        do i = 1_i4, 4_i4
          mask(i,source_j) = mod(i+j, 3_i4) /= 0_i4
        end do
      end do
      call source%init(4_i4, 3_i4, xllcorner=10.0_dp, yllcorner=20.0_dp, cellsize=2.0_dp, &
                       mask=mask, y_direction=direction)
      do mode = 1_i4, 3_i4
        resolution = real(2_i4 ** (mode-1_i4), dp)
        call source%gen_grid(target, target_resolution=resolution, llcorner=[2.0_dp,12.0_dp], &
                             dims=[20_i4,18_i4], estimate_aux=.false.)
        ! Independent rectangle intersections in geographic coordinates; edge-only contact has zero area.
        expected_area = 0.0_dp
        do j = 1_i4, 18_i4
          y0 = 12.0_dp + real(merge(j-1_i4,18_i4-j,direction == bottom_up),dp) * resolution
          do i = 1_i4, 20_i4
            x0 = 2.0_dp + real(i-1_i4,dp) * resolution
            do sj = 1_i4, 3_i4
              source_j = merge(sj,4_i4-sj,direction == bottom_up)
              sy0 = 20.0_dp + real(sj-1_i4,dp) * 2.0_dp
              do si = 1_i4, 4_i4
                if (.not. mask(si,source_j)) cycle
                sx0 = 10.0_dp + real(si-1_i4,dp) * 2.0_dp
                overlap = max(0.0_dp,min(x0+resolution,sx0+2.0_dp)-max(x0,sx0)) * &
                          max(0.0_dp,min(y0+resolution,sy0+2.0_dp)-max(y0,sy0))
                expected_area(i,j) = expected_area(i,j) + overlap
              end do
            end do
          end do
        end do
        expected_mask = expected_area > 0.0_dp
        call test%assert_equal([target%nx,target%ny], [20_i4,18_i4])
        call test%assert_close([target%xllcorner,target%yllcorner], [2.0_dp,12.0_dp], 1.e-12_dp)
        call test%assert_equal(target%mask, expected_mask)
        call test%assert_close(target%cell_area, pack(expected_area,expected_mask), 1.e-12_dp)
        call test%assert_close(target%total_area(), source%total_area(), 1.e-12_dp)
        call test%assert_false(target%has_aux_coords())
        if (mode == 3_i4) then
          target = source%derive_coarse_grid(resolution, llcorner=[2.0_dp,12.0_dp], &
            dims=[20_i4,18_i4], estimate_aux=.false., area_method=area_count)
          call test%assert_close(target%cell_area, pack(expected_area,expected_mask), 1.e-12_dp)
          target = source%derive_coarse_grid(resolution, llcorner=[2.0_dp,12.0_dp], &
            dims=[20_i4,18_i4], estimate_aux=.false., area_method=area_full)
          call test%assert_close(target%total_area(), real(count(expected_mask),dp)*resolution**2, 1.e-12_dp)
        end if
      end do

      target = source%derive_coarse_grid(4.0_dp, llcorner=[100.0_dp,100.0_dp], &
                                         dims=[3_i4,2_i4], estimate_aux=.false.)
      call test%assert_equal(target%ncells, 0_i8, 'a disjoint coarse rectangle is entirely inactive')
      call test%assert_equal(size(target%cell_area), 0)
      target = source%derive_fine_grid(1.0_dp, llcorner=[-100.0_dp,-100.0_dp], &
                                       dims=[3_i4,2_i4], estimate_aux=.false.)
      call test%assert_equal(target%ncells, 0_i8, 'a disjoint fine rectangle is entirely inactive')
      call test%assert_equal(size(target%cell_area), 0)
      target = source%derive_grid(target_resolution=2.0_dp, llcorner=[12.0_dp,22.0_dp], &
                                  dims=[1_i4,1_i4], estimate_aux=.false., estimate_area=.false.)
      call test%assert_equal([target%nx,target%ny], [1_i4,1_i4], 'explicit dimensions allow source cropping')
      call test%assert_false(allocated(target%cell_area))
      target = source%derive_fine_grid(2.0_dp,llcorner=[12.0_dp,22.0_dp],dims=[1_i4,1_i4],estimate_aux=.false.)
      call test%assert_close([target%xllcorner,target%yllcorner], [12.0_dp,22.0_dp], 1.e-12_dp, &
        'fine-grid entrypoint retains its mapping convention at equal resolution')
      call test%assert_equal(target%ncells, 1_i8)
      call test%assert_close(target%cell_area(1), 4.0_dp, 1.e-12_dp)
    end do
  end subroutine test_derivation_rectangles

  !> \brief Check periodic derivation rectangles.
  subroutine test_periodic_derivation_rectangles(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, target
    integer(i4) :: direction, dims(2)
    real(dp) :: corner(2)
    logical :: mask(12,2)

    do direction = top_down, bottom_up
      call source%init(12_i4, 2_i4, yllcorner=-30.0_dp, cellsize=30.0_dp, &
                       coordsys=spherical, y_direction=direction)
      target = source%derive_grid(upscaling_factor=2_i4)
      call test%assert_true(target%is_periodic())
      call test%assert_equal([target%nx,target%ny], [6_i4,1_i4])
      call test%assert_close(target%total_area(), source%total_area(), 1.0_dp)
      target = source%derive_grid(downscaling_factor=2_i4)
      call test%assert_true(target%is_periodic())
      call test%assert_equal([target%nx,target%ny], [24_i4,4_i4])
      call test%assert_close(target%total_area(), source%total_area(), 1.0_dp)
      target = source%derive_grid(target_resolution=30.0_dp)
      call test%assert_true(target%is_periodic())
      call test%assert_equal([target%nx,target%ny], [12_i4,2_i4])

      target = source%derive_coarse_grid(60.0_dp, llcorner=[300.0_dp,-30.0_dp], dims=[1_i4,1_i4])
      call test%assert_false(target%is_periodic())
      call test%assert_true(all(target%mask))
      call test%assert_close(target%cell_area(1), 4.0_dp*source%cell_area(1), 1.0_dp)
      target = source%derive_fine_grid(15.0_dp, llcorner=[315.0_dp,-15.0_dp], dims=[3_i4,2_i4])
      call test%assert_false(target%is_periodic())
      call test%assert_true(all(target%mask))
      target = source%derive_coarse_grid(60.0_dp, llcorner=[0.0_dp,-90.0_dp], &
                                         dims=[6_i4,2_i4], estimate_aux=.false.)
      call test%assert_true(target%is_periodic(), 'latitude padding remains supported')
      call test%assert_equal(target%ncells, 6_i8)
      target = source%derive_fine_grid(15.0_dp, llcorner=[0.0_dp,-60.0_dp], &
                                       dims=[24_i4,6_i4], estimate_aux=.false.)
      call test%assert_true(target%is_periodic())
      call test%assert_equal(target%ncells, 96_i8)

      mask = .false.
      mask(11:12,:) = .true.
      call source%init(12_i4, 2_i4, yllcorner=-30.0_dp, cellsize=30.0_dp, &
                       coordsys=spherical, y_direction=direction, mask=mask)
      call source%mask_extent(60.0_dp, dims, llcorner=corner)
      call test%assert_close(corner, [300.0_dp,-30.0_dp], 1.e-12_dp)
      call test%assert_equal(dims, [1_i4,1_i4])
      target = source%derive_coarse_grid(60.0_dp, llcorner=corner, dims=dims)
      call test%assert_false(target%is_periodic())
      call test%assert_close(target%total_area(), source%total_area(), 1.0_dp)
    end do
  end subroutine test_periodic_derivation_rectangles

  !> \brief Check auxiliary coordinates on cropped derived grids.
  subroutine test_derivation_crop_aux(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, target
    integer(i4) :: direction, i, j

    do direction = top_down, bottom_up
      call source%init(6_i4, 4_i4, cellsize=1.0_dp, y_direction=direction)
      allocate(source%lon(6,4),source%lat(6,4))
      do j = 1_i4, 4_i4
        source%lat(:,j) = source%y_center(j)
        do i = 1_i4, 6_i4
          source%lon(i,j) = source%x_center(i)
        end do
      end do
      source%cell_area = 2.0_dp
      call source%gen_coarse_grid(target, 2.0_dp, llcorner=[1.0_dp,1.0_dp], dims=[2_i4,1_i4])
      call test%assert_close(target%cell_area, [8.0_dp,8.0_dp], 1.e-12_dp, 'sum areas use only cropped source cells')
      call test%assert_close(target%lon(:,1), [2.0_dp,4.0_dp], 1.e-12_dp)
      call test%assert_close(target%lat(:,1), [2.0_dp,2.0_dp], 1.e-12_dp)
      target = source%derive_coarse_grid(2.0_dp, llcorner=[1.0_dp,1.0_dp], dims=[2_i4,1_i4], area_method=area_full)
      call test%assert_close(target%cell_area, [4.0_dp,4.0_dp], 1.e-12_dp)
      target = source%derive_coarse_grid(2.0_dp, llcorner=[1.0_dp,1.0_dp], dims=[2_i4,1_i4], area_method=area_count)
      call test%assert_close(target%cell_area, [4.0_dp,4.0_dp], 1.e-12_dp)
      target = source%derive_coarse_grid(2.0_dp,llcorner=[-4.0_dp,-4.0_dp],dims=[5_i4,4_i4],estimate_aux=.false.)
      call test%assert_false(target%has_aux_coords(), 'explicitly disabling aux estimation permits padding with source aux present')
      call test%assert_close(target%total_area(), 48.0_dp, 1.e-12_dp)

      call source%init(4_i4, 3_i4, cellsize=2.0_dp, y_direction=direction)
      allocate(source%lon(4,3),source%lat(4,3))
      do j = 1_i4, 3_i4
        source%lat(:,j) = source%y_center(j)
        do i = 1_i4, 4_i4
          source%lon(i,j) = source%x_center(i)
        end do
      end do
      call source%gen_fine_grid(target, 1.0_dp, llcorner=[1.0_dp,1.0_dp], dims=[3_i4,2_i4])
      call test%assert_close(target%lon(:,1), [1.5_dp,2.5_dp,3.5_dp], 1.e-12_dp)
      do j = 1_i4, 2_i4
        call test%assert_close(target%lat(:,j), [(target%y_center(j),i=1,3)], 1.e-12_dp)
      end do
      call test%assert_close(target%total_area(), 6.0_dp, 1.e-12_dp)
      call test%assert_false(source%has_aux_vertices())
      target = source%derive_fine_grid(1.0_dp,llcorner=[-4.0_dp,-4.0_dp],dims=[16_i4,14_i4],estimate_aux=.false.)
      call test%assert_false(target%has_aux_coords())
      call test%assert_close(target%total_area(), 48.0_dp, 1.e-12_dp)
    end do
  end subroutine test_derivation_crop_aux

  !> \brief Check derivation padded origins.
  subroutine test_derivation_padded_origins(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, target
    integer(i4) :: direction, dims(2)
    logical :: empty_mask(4,3)

    empty_mask = .false.
    do direction = top_down, bottom_up
      call source%init(4_i4, 3_i4, cellsize=1.0_dp, y_direction=direction)
      target = source%derive_coarse_grid(2.0_dp, llcorner=[-6.0_dp,-4.0_dp], estimate_aux=.false.)
      call test%assert_close([target%xllcorner,target%yllcorner], [-6.0_dp,-4.0_dp], 1.e-12_dp)
      call test%assert_equal(source%get_offset(target), [-6_i4,-4_i4])
      call test%assert_equal([target%nx,target%ny], [5_i4,4_i4])
      call test%assert_close(target%total_area(), 12.0_dp, 1.e-12_dp)
      call test%assert_equal(target%ncells, 4_i8)
      call test%assert_false(any(target%mask(1:3,:)))

      call source%init(4_i4, 3_i4, cellsize=2.0_dp, y_direction=direction)
      target = source%derive_fine_grid(1.0_dp, llcorner=[-6.0_dp,-4.0_dp], estimate_aux=.false.)
      call test%assert_close([target%xllcorner,target%yllcorner], [-6.0_dp,-4.0_dp], 1.e-12_dp)
      call test%assert_equal(target%get_offset(source), [6_i4,4_i4])
      call test%assert_equal([target%nx,target%ny], [14_i4,10_i4])
      call test%assert_equal(target%ncells, 48_i8)
      call test%assert_close(target%total_area(), 48.0_dp, 1.e-12_dp)
      call test%assert_false(any(target%mask(1:6,:)))

      call source%init(4_i4, 3_i4, cellsize=2.0_dp, mask=empty_mask, y_direction=direction)
      call source%mask_extent(4.0_dp, dims, origin=[-8.0_dp,-8.0_dp])
      target = source%derive_coarse_grid(4.0_dp, llcorner=[-8.0_dp,-8.0_dp], dims=dims, estimate_aux=.false.)
      call test%assert_equal([target%nx,target%ny], [4_i4,4_i4], 'empty masks retain full-source automatic bounds')
      call test%assert_equal(target%ncells, 0_i8)
      call source%mask_extent(1.0_dp, dims, origin=[-4.0_dp,-4.0_dp])
      target = source%derive_fine_grid(1.0_dp, llcorner=[-4.0_dp,-4.0_dp], dims=dims, estimate_aux=.false.)
      call test%assert_equal([target%nx,target%ny], [12_i4,10_i4])
      call test%assert_equal(target%ncells, 0_i8)
    end do
  end subroutine test_derivation_padded_origins

  !> \brief Check auxiliary coordinates for both grid row orders.
  subroutine test_offset_aux_directions(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: fine, coarse
    integer(i4) :: fd, cd, i, j

    do cd = top_down, bottom_up
      do fd = top_down, bottom_up
        call coarse%init(2_i4, 2_i4, cellsize=2.0_dp, y_direction=cd)
        allocate(coarse%lon(2,2), coarse%lat(2,2))
        do j = 1_i4, 2_i4
          coarse%lat(:,j) = coarse%y_center(j)
          do i = 1_i4, 2_i4
            coarse%lon(i,j) = coarse%x_center(i)
          end do
        end do
        call fine%init(2_i4, 2_i4, xllcorner=1.0_dp, yllcorner=1.0_dp, cellsize=1.0_dp, y_direction=fd)
        call fine%downscale_aux_coords(coarse)
        call test%assert_close(fine%lon(:,1), [1.5_dp, 2.5_dp], 1.e-12_dp)
        do j = 1_i4, 2_i4
          call test%assert_close(fine%lat(1,j), fine%y_center(j), 1.e-12_dp)
        end do
        call test%assert_false(coarse%has_aux_vertices(), 'temporary source vertices are released')
      end do
    end do
  end subroutine test_offset_aux_directions


  !> \brief Round-trip grid geometry through NetCDF and ASCII files.
  subroutine test_grid(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: cgrid, fgrid, rgrid, agrid
    type(NcDataset) :: nc
    type(NcDimension) :: x_dim, y_dim
    type(NcVariable) :: var
    real(dp), parameter :: t = 1.0e-5_dp
    integer(i8) :: i
    real(dp), allocatable :: dummyv1(:), dummyv2(:), dummyv3(:), dummy1(:,:), dummy2(:,:), dummy3(:,:)
    logical, allocatable :: mask1(:,:)

    call cgrid%init( &
      nx=2, ny=3, xllcorner=3973369.0_dp, yllcorner=2735847.0_dp, cellsize=72000.0_dp, coordsys=cartesian, &
      mask=reshape([.true., .true., .true., .true., .true., .false.], [2, 3]), y_direction=bottom_up)

    allocate(cgrid%lon(cgrid%nx, cgrid%ny))
    allocate(cgrid%lat(cgrid%nx, cgrid%ny))
    cgrid%lon(:,:) = reshape([ 5.8252_dp,  6.7885_dp,  5.7714_dp,  6.7470_dp,  5.7157_dp,  6.7042_dp], [2, 3])
    cgrid%lat(:,:) = reshape([47.9806_dp, 48.0130_dp, 48.6272_dp, 48.6600_dp, 49.2736_dp, 49.3069_dp], [2, 3])
    call cgrid%estimate_aux_vertices()

    fgrid = cgrid%derive_grid(downscaling_factor=3)

    ! write NetCDF
    nc = NcDataset("6x9.nc", "w")
    call cgrid%to_netcdf(nc)
    x_dim = nc%getDimension("x")
    y_dim = nc%getDimension("y")
    var = nc%setVariable("test", "f64", [x_dim, y_dim])
    call var%setFillValue(nodata_dp)
    call var%setAttribute("missing_value", nodata_dp)
    call var%setAttribute("coordinates", "lat lon")
    dummyv1 = [(real(i, dp), i=1_i8,cgrid%ncells)]
    dummy1 = cgrid%unpack(dummyv1)
    call var%setData(dummy1)
    call nc%close()

    ! read NetCDF
    call rgrid%from_netcdf("6x9.nc", var="test")

    ! ascii IO
    call rgrid%to_ascii_file("6x9.txt")
    call agrid%from_ascii_file("6x9.txt")

    ! correct reading from ascii
    call test%assert_equal(rgrid%y_direction, bottom_up, 'before ascii bottom_up')
    call test%assert_equal(agrid%y_direction, top_down, 'after ascii top_down')
    call test%assert_equal(rgrid%ncells, agrid%ncells)
    call test%assert_equal(rgrid%nx, agrid%nx)
    call test%assert_equal(rgrid%ny, agrid%ny)
    call test%assert_close(rgrid%xllcorner, agrid%xllcorner, t, 'ascii xllcorner compare')
    call test%assert_close(rgrid%yllcorner, agrid%yllcorner, t, 'ascii yllcorner compare')
    call test%assert_equal(rgrid%mask, flipped(agrid%mask, 2), 'mask compare after ascii write')

    call test%assert_equal(fgrid%ncells, 45_i8)
    call test%assert_equal(fgrid%nx, 6)
    call test%assert_equal(fgrid%ny, 9)
    call test%assert_close(fgrid%xllcorner, cgrid%xllcorner, t, 'xllcorner compare')
    call test%assert_close(fgrid%yllcorner, cgrid%yllcorner, t, 'yllcorner compare')

    call test%assert_equal(rgrid%ncells, 5_i8)
    call test%assert_equal(rgrid%nx, 2)
    call test%assert_equal(rgrid%ny, 3)
    call test%assert_equal(rgrid%xllcorner, cgrid%xllcorner)
    call test%assert_equal(rgrid%yllcorner, cgrid%yllcorner)

    call test%assert_true(rgrid%has_aux_coords())
    call test%assert_true(rgrid%has_aux_vertices())

  end subroutine test_grid

  !> \brief Check axes and extent.
  subroutine test_axes_and_extent(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: x_min, x_max, y_min, y_max, x_size, y_size
    real(dp), allocatable :: ax(:), ay(:), xv(:), yv(:), xb(:,:), yb(:,:)

    call grid%init(nx=3, ny=2, xllcorner=10.0_dp, yllcorner=20.0_dp, cellsize=2.0_dp, coordsys=cartesian, y_direction=top_down)

    ax = grid%x_axis()
    ay = grid%y_axis()
    xv = grid%x_vertices()
    yv = grid%y_vertices()
    xb = grid%x_bounds()
    yb = grid%y_bounds()
    call grid%extent(x_min, x_max, y_min, y_max, x_size, y_size)

    call test%assert_close(ax, [11.0_dp, 13.0_dp, 15.0_dp], 1.0e-4_dp, 'x_axis centers')
    call test%assert_close(ay, [23.0_dp, 21.0_dp], 1.0e-4_dp, 'y_axis respects top_down')
    call test%assert_close(xv, [10.0_dp, 12.0_dp, 14.0_dp, 16.0_dp], 1.0e-4_dp, 'x_vertices')
    call test%assert_close(yv, [24.0_dp, 22.0_dp, 20.0_dp], 1.0e-4_dp, 'y_vertices follow direction')
    call test%assert_close((xb(1,:)), [10.0_dp, 12.0_dp, 14.0_dp], 1.0e-4_dp, 'x_bounds lower edges')
    call test%assert_close((xb(2,:)), [12.0_dp, 14.0_dp, 16.0_dp], 1.0e-4_dp, 'x_bounds upper edges')
    call test%assert_close((yb(1,:)), [24.0_dp, 22.0_dp], 1.0e-4_dp, 'y_bounds lower edges (top_down)')
    call test%assert_close((yb(2,:)), [22.0_dp, 20.0_dp], 1.0e-4_dp, 'y_bounds upper edges (top_down)')
    call test%assert_close([x_min, x_max, y_min, y_max, x_size, y_size], [10.0_dp, 16.0_dp, 20.0_dp, 24.0_dp, 6.0_dp, 4.0_dp], &
      1.0e-4_dp, &
      'extent values')
    call test%assert_false(grid%any_missing(), 'default mask has no missing cells')
  end subroutine test_axes_and_extent

  !> \brief Check mask ids and pack.
  subroutine test_mask_ids_and_pack(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(3, 2)
    integer(i4), allocatable :: mat(:, :), unpacked(:, :)
    integer(i4), allocatable :: packed(:)
    integer(i8), allocatable :: ids(:, :)

    mask = reshape([.true., .false., .true., .true., .true., .false.], [3, 2])
    call grid%init(nx=3, ny=2, cellsize=1.0_dp, mask=mask, y_direction=bottom_up)

    call test%assert_true(grid%has_mask(), 'mask is allocated')
    call test%assert_true(grid%any_missing(), 'missing cells tracked in mask')
    ids = grid%id_matrix()
    call test%assert_equal(ids, reshape([1_i8, nodata_i8, 2_i8, 3_i8, 4_i8, nodata_i8], [3, 2]), 'id matrix respects mask')

    call test%assert_equal(grid%cell_id([1_i4, 2_i4]), 3_i8)
    call test%assert_equal(grid%cell_id([3_i4, 1_i4]), 2_i8)

    allocate(mat(3, 2))
    mat = reshape([1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4], [3, 2])
    packed = grid%pack(mat)
    call test%assert_equal(packed, [1_i4, 3_i4, 4_i4, 5_i4], 'packed values follow mask order')
    unpacked = grid%unpack(packed)
    call test%assert_equal(unpacked, reshape([1_i4, nodata_i4, 3_i4, 4_i4, 5_i4, nodata_i4], [3, 2]), &
      'unpack inserts nodata for masked cells')
  end subroutine test_mask_ids_and_pack

  !> \brief Check border mask.
  subroutine test_border_mask(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: full_grid, hole_grid, sparse_grid, sph
    logical :: full(3, 3), hole(3, 3), sparse(3, 3), expected3(3, 3)
    logical :: sph_mask(4, 3), expected4(4, 3)
    logical, allocatable :: border(:, :)

    full = .true.
    call full_grid%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=full)
    call full_grid%border_mask(border)
    expected3 = .true.
    expected3(2, 2) = .false.
    call test%assert_equal(border, expected3, 'full Cartesian mask has only the inner cell off the border')

    hole = .true.
    hole(2, 2) = .false.
    call hole_grid%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=hole)
    call hole_grid%border_mask(border)
    expected3 = .true.
    expected3(2, 2) = .false.
    call test%assert_equal(border, expected3, 'hole makes all active neighbors border cells')

    sparse = .false.
    sparse(2, 2) = .true.
    call sparse_grid%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=sparse)
    call sparse_grid%border_mask(border)
    expected3 = .false.
    expected3(2, 2) = .true.
    call test%assert_equal(border, expected3, 'isolated active cell is a border cell')

    sph_mask = .true.
    call sph%init(nx=4, ny=3, xllcorner=0.0_dp, yllcorner=-90.0_dp, cellsize=90.0_dp, &
                  coordsys=spherical, y_direction=bottom_up, mask=sph_mask)
    call sph%border_mask(border)
    expected4 = .false.
    expected4(:, 1) = .true.
    expected4(:, 3) = .true.
    call test%assert_equal(border, expected4, 'periodic spherical grid wraps x-neighbors but keeps y borders')
  end subroutine test_border_mask

  !> \brief Check connected mask.
  subroutine test_connected_mask(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid, sph_grid
    logical :: mask(5, 4), expected(5, 4), wrap_mask(4, 2), wrap_expected(4, 2)
    logical, allocatable :: component(:, :), grid_component(:, :)
    real(dp) :: coords(2)
    integer(i4) :: i, j

    mask = .false.
    mask(1, 1) = .true.
    mask(2, 2) = .true.
    mask(3, 2) = .true.
    mask(5, 3) = .true.
    mask(5, 4) = .true.

    call connected_mask(mask, 1_i4, 1_i4, component)
    expected = .false.
    expected(1, 1) = .true.
    expected(2, 2) = .true.
    expected(3, 2) = .true.
    call test%assert_equal(component, expected, 'connected_mask follows 8-neighbor diagonal connections')

    call connected_mask(mask, 5_i4, 4_i4, component)
    expected = .false.
    expected(5, 3) = .true.
    expected(5, 4) = .true.
    call test%assert_equal(component, expected, 'connected_mask returns the separated component containing the seed')

    wrap_mask = .false.
    wrap_mask(1, 1) = .true.
    wrap_mask(4, 1) = .true.
    call connected_mask(wrap_mask, 1_i4, 1_i4, component)
    wrap_expected = .false.
    wrap_expected(1, 1) = .true.
    call test%assert_equal(component, wrap_expected, 'connected_mask does not wrap x-neighbors by default')
    call connected_mask(wrap_mask, 1_i4, 1_i4, component, periodic_x=.true.)
    wrap_expected(4, 1) = .true.
    call test%assert_equal(component, wrap_expected, 'connected_mask connects x-edge neighbors when periodic_x is true')

    call grid%init(nx=5, ny=4, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, coordsys=cartesian, &
                   mask=mask, y_direction=bottom_up)
    coords = [0.5_dp, 0.5_dp]
    call grid%connected_mask(coords, grid_component)
    expected = .false.
    expected(1, 1) = .true.
    expected(2, 2) = .true.
    expected(3, 2) = .true.
    call test%assert_equal(grid_component, expected, 'grid connected_mask resolves regular coordinates through closest_cell_id')

    allocate(grid%lon(5, 4), grid%lat(5, 4))
    do j = 1_i4, 4_i4
      do i = 1_i4, 5_i4
        grid%lon(i, j) = real(10_i4 * i, dp)
        grid%lat(i, j) = real(50_i4 + j, dp)
      end do
    end do
    coords = [20.0_dp, 52.0_dp]
    call grid%connected_mask(coords, grid_component, use_aux=.true.)
    call test%assert_equal(grid_component, expected, 'grid connected_mask resolves auxiliary lon-lat coordinates')

    call sph_grid%init( &
      nx=4, ny=2, xllcorner=0.0_dp, yllcorner=-90.0_dp, cellsize=90.0_dp, coordsys=spherical, mask=wrap_mask, &
      y_direction=bottom_up)
    coords = [45.0_dp, -45.0_dp]
    call sph_grid%connected_mask(coords, grid_component)
    call test%assert_equal(grid_component, wrap_expected, 'grid connected_mask wraps periodic spherical x-neighbors')
  end subroutine test_connected_mask

  !> \brief Check polygon mask.
  subroutine test_polygon_mask(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid, aux_grid, sph_grid
    logical :: mask(4, 3), expected(4, 3), aux_expected(3, 2)
    logical, allocatable :: poly_mask(:, :)
    logical, allocatable :: sph_expected(:, :)
    real(dp) :: polygon(4, 2), aux_polygon(4, 2), sph_polygon(4, 2)

    mask = .true.
    mask(2, 2) = .false.
    mask(3, 3) = .false.
    call grid%init(nx=4, ny=3, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
                   coordsys=cartesian, y_direction=bottom_up, mask=mask)

    polygon(1, :) = [1.5_dp, 0.5_dp]
    polygon(2, :) = [3.5_dp, 0.5_dp]
    polygon(3, :) = [3.5_dp, 2.5_dp]
    polygon(4, :) = [1.5_dp, 2.5_dp]
    call grid%polygon_mask(polygon, poly_mask)

    expected = .false.
    expected(2:4, 1:3) = .true.
    expected(2, 2) = .false.
    expected(3, 3) = .false.
    call test%assert_equal(poly_mask, expected, 'polygon_mask includes boundary centers and intersects the active mask')

    call aux_grid%init(nx=3, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    allocate(aux_grid%lon(3, 2), aux_grid%lat(3, 2))
    aux_grid%lon = reshape([10.0_dp, 20.0_dp, 30.0_dp, 10.0_dp, 20.0_dp, 30.0_dp], [3, 2])
    aux_grid%lat = reshape([50.0_dp, 50.0_dp, 50.0_dp, 60.0_dp, 60.0_dp, 60.0_dp], [3, 2])

    aux_polygon(1, :) = [15.0_dp, 45.0_dp]
    aux_polygon(2, :) = [25.0_dp, 45.0_dp]
    aux_polygon(3, :) = [25.0_dp, 55.0_dp]
    aux_polygon(4, :) = [15.0_dp, 55.0_dp]
    call aux_grid%polygon_mask(aux_polygon, poly_mask, use_aux=.true.)

    aux_expected = .false.
    aux_expected(2, 1) = .true.
    call test%assert_equal(poly_mask, aux_expected, 'polygon_mask can use auxiliary lon-lat centers')

    call sph_grid%init(nx=360, ny=1, xllcorner=0.0_dp, yllcorner=69.5_dp, cellsize=1.0_dp, &
                       coordsys=spherical, y_direction=bottom_up)

    sph_polygon(1, :) = [-45.0_dp, 69.0_dp]
    sph_polygon(2, :) = [-43.0_dp, 69.0_dp]
    sph_polygon(3, :) = [-43.0_dp, 71.0_dp]
    sph_polygon(4, :) = [-45.0_dp, 71.0_dp]
    call sph_grid%polygon_mask(sph_polygon, poly_mask)

    allocate(sph_expected(360, 1))
    sph_expected = .false.
    sph_expected(316:317, 1) = .true.
    call test%assert_equal(poly_mask, sph_expected, 'polygon_mask normalizes negative longitudes on regular spherical grids')
  end subroutine test_polygon_mask

  !> \brief Check copy to.
  subroutine test_copy_to(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid, same, masked, explicit_area, sub_default, sub_keep, sup_keep, mixed_keep
    type(grid_t) :: crop, crop_explicit, crop_sub_keep, crop_sup_keep, top_grid, top_crop
    type(grid_t) :: edge_grid, edge_crop
    logical :: mask(3, 2), mixed_mask(3, 2), sub_mask(3, 2), sup_mask(3, 2)
    logical :: crop_expected_mask(2, 1), crop_sub_mask(3, 2), crop_sup_mask(3, 2), top_expected_mask(1, 1)
    logical, allocatable :: selection(:, :)
    logical :: expected_selection(3, 2)
    logical :: edge_expected_selection(5, 1)
    real(dp) :: area(3, 2)
    real(dp), allocatable :: area_packed(:), expected_area(:)
    real(dp) :: expected_crop_lat(2, 1), expected_crop_vertices(3, 2)
    integer(i4) :: bbox_ids(4)
    integer(i8) :: i

    mask = reshape([.true., .false., .true., .true., .true., .false.], [3, 2])
    call grid%init(nx=3, ny=2, xllcorner=10.0_dp, yllcorner=20.0_dp, cellsize=2.0_dp, &
                   coordsys=cartesian, y_direction=bottom_up, mask=mask)
    allocate(grid%lat(3, 2), grid%lon(3, 2), grid%lat_vertices(4, 3), grid%lon_vertices(4, 3))
    grid%lat = reshape([(real(i, dp), i=1_i8, 6_i8)], [3, 2])
    grid%lon = grid%lat + 10.0_dp
    grid%lat_vertices = reshape([(real(i, dp), i=1_i8, 12_i8)], [4, 3])
    grid%lon_vertices = grid%lat_vertices + 20.0_dp
    grid%cell_area = [101.0_dp, 102.0_dp, 103.0_dp, 104.0_dp]

    call grid%copy_to(same)
    call test%assert_true(grid%is_matching(same, aux=.true.), 'copy_to without mask preserves grid and aux metadata')
    call test%assert_close(same%cell_area, grid%cell_area, 1.0e-12_dp, 'copy_to without mask preserves packed area')

    mixed_mask = reshape([.true., .true., .true., .false., .true., .true.], [3, 2])
    call grid%copy_to(masked, mask=mixed_mask)
    call test%assert_equal(masked%ncells, count(mixed_mask, kind=i8), 'copy_to with mask updates active-cell count')
    call test%assert_equal(masked%mask, mixed_mask, 'copy_to with mask stores the new mask')
    allocate(expected_area(masked%ncells), source=4.0_dp)
    call test%assert_close(masked%cell_area, expected_area, 1.0e-12_dp, 'copy_to with mask recalculates regular cell area')
    call test%assert_close(masked%lat, grid%lat, 1.0e-12_dp, 'copy_to with mask preserves aux centers')
    call test%assert_close(masked%lat_vertices, grid%lat_vertices, 1.0e-12_dp, 'copy_to with mask preserves aux vertices')

    sub_mask = reshape([.true., .false., .false., .true., .true., .false.], [3, 2])
    call grid%copy_to(sub_default, mask=sub_mask)
    deallocate(expected_area)
    allocate(expected_area(sub_default%ncells), source=4.0_dp)
    call test%assert_close(sub_default%cell_area, expected_area, 1.0e-12_dp, 'sub-mask recalculates area by default')
    call grid%copy_to(sub_keep, mask=sub_mask, keep_sub_cell_area=.true.)
    expected_area = [101.0_dp, 103.0_dp, 104.0_dp]
    call test%assert_close(sub_keep%cell_area, expected_area, 1.0e-12_dp, 'sub-mask can preserve source area')

    sup_mask = reshape([.true., .true., .true., .true., .true., .false.], [3, 2])
    call grid%copy_to(sup_keep, mask=sup_mask, keep_sub_cell_area=.true.)
    deallocate(expected_area)
    allocate(expected_area(sup_keep%ncells), source=4.0_dp)
    call test%assert_close(sup_keep%cell_area, expected_area, 1.0e-12_dp, 'sup-mask recalculates area')
    call grid%copy_to(mixed_keep, mask=mixed_mask, keep_sub_cell_area=.true.)
    deallocate(expected_area)
    allocate(expected_area(mixed_keep%ncells), source=4.0_dp)
    call test%assert_close(mixed_keep%cell_area, expected_area, 1.0e-12_dp, 'mixed-mask recalculates area')

    area = reshape([(10.0_dp + real(i, dp), i=1_i8, 6_i8)], [3, 2])
    area_packed = pack(area, mixed_mask)
    call grid%copy_to(explicit_area, mask=mixed_mask, cell_area=area, keep_sub_cell_area=.true.)
    call test%assert_close(explicit_area%cell_area, area_packed, 1.0e-12_dp, 'copy_to packs explicit 2D area')

    call grid%copy_to(crop, bbox=[12.0_dp, 20.0_dp, 16.0_dp, 22.0_dp], selection=selection, bbox_ids=bbox_ids)
    crop_expected_mask = reshape([.false., .true.], [2, 1])
    expected_selection = reshape([.false., .false., .true., .false., .false., .false.], [3, 2])
    expected_crop_lat = reshape([2.0_dp, 3.0_dp], [2, 1])
    expected_crop_vertices = reshape([2.0_dp, 3.0_dp, 4.0_dp, 6.0_dp, 7.0_dp, 8.0_dp], [3, 2])
    call test%assert_equal(crop%nx, 2_i4, 'bbox crop updates x dimension')
    call test%assert_equal(crop%ny, 1_i4, 'bbox crop updates y dimension')
    call test%assert_close(crop%xllcorner, 12.0_dp, 1.0e-12_dp, 'bbox crop updates x lower-left')
    call test%assert_close(crop%yllcorner, 20.0_dp, 1.0e-12_dp, 'bbox crop updates y lower-left')
    call test%assert_equal(crop%mask, crop_expected_mask, 'bbox crop cuts the source mask')
    call test%assert_equal(selection, expected_selection, 'bbox crop returns source-sized selection')
    call test%assert_equal(bbox_ids, [2_i4, 1_i4, 3_i4, 1_i4], 'bbox crop returns source storage ids')
    deallocate(expected_area)
    allocate(expected_area(1), source=102.0_dp)
    call test%assert_close(crop%cell_area, expected_area, 1.0e-12_dp, 'bbox crop preserves source packed area')
    call test%assert_close(crop%lat, expected_crop_lat, 1.0e-12_dp, 'bbox crop cuts aux centers')
    call test%assert_close(crop%lat_vertices, expected_crop_vertices, 1.0e-12_dp, 'bbox crop cuts aux vertices')

    area_packed = [12.0_dp, 13.0_dp, 15.0_dp, 16.0_dp]
    call grid%copy_to(crop_explicit, mask=mixed_mask, cell_area=area, &
                      bbox=[12.0_dp, 20.0_dp, 16.0_dp, 24.0_dp])
    call test%assert_close(crop_explicit%cell_area, area_packed, 1.0e-12_dp, 'bbox packs explicit area slice')

    crop_sub_mask = mask
    crop_sub_mask(2, 2) = .false.
    call grid%copy_to(crop_sub_keep, mask=crop_sub_mask, keep_sub_cell_area=.true., bbox=[10.0_dp, 20.0_dp, 14.0_dp, 24.0_dp])
    deallocate(expected_area)
    allocate(expected_area(2))
    expected_area = [101.0_dp, 103.0_dp]
    call test%assert_close(crop_sub_keep%cell_area, expected_area, 1.0e-12_dp, 'bbox sub-mask can preserve source area')

    crop_sup_mask = mask
    crop_sup_mask(2, 1) = .true.
    call grid%copy_to(crop_sup_keep, mask=crop_sup_mask, keep_sub_cell_area=.true., bbox=[12.0_dp, 20.0_dp, 16.0_dp, 22.0_dp])
    deallocate(expected_area)
    allocate(expected_area(crop_sup_keep%ncells), source=4.0_dp)
    call test%assert_close(crop_sup_keep%cell_area, expected_area, 1.0e-12_dp, 'bbox sup-mask recalculates area')

    call top_grid%init(nx=3, ny=2, xllcorner=10.0_dp, yllcorner=20.0_dp, cellsize=2.0_dp, y_direction=top_down, mask=mask)
    call top_grid%copy_to(top_crop, bbox=[10.0_dp, 22.0_dp, 12.0_dp, 24.0_dp], bbox_ids=bbox_ids)
    top_expected_mask = reshape([.true.], [1, 1])
    call test%assert_equal(top_crop%y_direction, top_down, 'bbox crop preserves top-down y direction')
    call test%assert_close(top_crop%yllcorner, 22.0_dp, 1.0e-12_dp, 'bbox crop uses physical y range')
    call test%assert_equal(top_crop%mask, top_expected_mask, 'bbox crop maps top-down y rows')
    call test%assert_equal(bbox_ids, [1_i4, 1_i4, 1_i4, 1_i4], 'top-down bbox ids use source storage order')

    call edge_grid%init(nx=5, ny=1, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=0.1_dp, y_direction=bottom_up)
    call edge_grid%copy_to(edge_crop, bbox=[0.1_dp, 0.0_dp, 0.3_dp, 0.1_dp], selection=selection, bbox_ids=bbox_ids)
    edge_expected_selection = reshape([.false., .true., .true., .false., .false.], [5, 1])
    call test%assert_equal(edge_crop%nx, 2_i4, 'bbox crop uses center-based x selection')
    call test%assert_close(edge_crop%xllcorner, 0.1_dp, 1.0e-12_dp, 'bbox crop excludes border-touching outside cell')
    call test%assert_equal(selection, edge_expected_selection, 'bbox crop selection uses cell centers')
    call test%assert_equal(bbox_ids, [2_i4, 1_i4, 3_i4, 1_i4], 'bbox crop center ids exclude border-touching cells')
  end subroutine test_copy_to

  !> \brief Check fill ids.
  subroutine test_fill_ids(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid, target_full, target_shrink, target_empty, target_flip
    type(grid_t) :: sph, sph_target_grid
    logical :: source_mask(5, 5), target_mask(5, 5), shrink_mask(5, 5), empty_mask(5, 5)
    logical :: sph_source(4, 1), sph_target(4, 1)
    integer(i8), allocatable :: ids(:)

    source_mask = .true.
    source_mask(3, 3) = .false.
    call grid%init(nx=5, ny=5, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=source_mask)

    target_mask = .true.
    call grid%copy_to(target_full, mask=target_mask)
    call grid%fill_ids(target_full, ids)
    call test%assert_equal(size(ids, kind=i8), 25_i8, 'fill_ids returns one id per target active cell')
    call test%assert_equal(ids(1:5), [1_i8, 2_i8, 3_i8, 4_i8, 5_i8], 'fill_ids maps overlapping first row directly')
    call test%assert_equal(ids(13), 8_i8, 'fill_ids maps interior target-only cell to nearest border source id')
    call grid%fill_ids(target_full, ids, use_index_distance=.true.)
    call test%assert_equal(ids(13), 8_i8, 'fill_ids Cartesian index fallback maps target-only cell to nearest border source id')

    shrink_mask = .false.
    shrink_mask(1, 1) = .true.
    shrink_mask(5, 5) = .true.
    call grid%copy_to(target_shrink, mask=shrink_mask)
    call grid%fill_ids(target_shrink, ids)
    call test%assert_equal(ids, [1_i8, 24_i8], 'fill_ids shrinked mask returns direct ids in target packed order')

    empty_mask = .false.
    call grid%copy_to(target_empty, mask=empty_mask)
    call grid%fill_ids(target_empty, ids)
    call test%assert_equal(size(ids, kind=i8), 0_i8, 'empty target mask returns an allocated empty id list')

    call target_flip%init(nx=5, ny=5, cellsize=1.0_dp, coordsys=cartesian, &
                          y_direction=top_down, mask=target_mask)
    call grid%fill_ids(target_flip, ids, use_index_distance=.true.)
    call test%assert_equal(ids(1:5), [20_i8, 21_i8, 22_i8, 23_i8, 24_i8], &
      'fill_ids writes flipped top target row in target packed order')
    call test%assert_equal(ids(21:25), [1_i8, 2_i8, 3_i8, 4_i8, 5_i8], &
      'fill_ids writes flipped bottom target row in target packed order')
    call test%assert_equal(ids(13), 8_i8, 'fill_ids uses source-oriented index distance for flipped targets')

    sph_source = .false.
    sph_source(1, 1) = .true.
    sph_target = .false.
    sph_target(4, 1) = .true.
    call sph%init(nx=4, ny=1, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=90.0_dp, &
                  coordsys=spherical, y_direction=bottom_up, mask=sph_source)
    call sph_target_grid%init(nx=4, ny=1, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=90.0_dp, &
                              coordsys=spherical, y_direction=bottom_up, mask=sph_target)
    call sph%fill_ids(sph_target_grid, ids)
    call test%assert_equal(ids, [1_i8], 'fill_ids spherical fallback uses periodic longitude distance')
    call sph%fill_ids(sph_target_grid, ids, use_index_distance=.true.)
    call test%assert_equal(ids, [1_i8], 'fill_ids spherical index fallback uses periodic i-j distance')
  end subroutine test_fill_ids

  !> \brief Check packed ID maps between grids.
  subroutine test_gen_id_map(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: source, same, submask, overlap, full, empty
    logical :: source_mask(3, 3), target_mask(3, 3)
    integer(i8) :: id_map(6), sub_to_source(4)

    source_mask = reshape([.true., .false., .true., &
                           .true., .true., .false., &
                           .false., .true., .true.], [3, 3])
    call source%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=source_mask)

    call same%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=source_mask)
    allocate(source%lat(3, 3), source%lon(3, 3))
    source%lat = 1.0_dp
    source%lon = 2.0_dp
    call source%gen_id_map(same, id_map, check_cover=.true., check_fill=.true.)
    call test%assert_equal(id_map, [1_i8, 2_i8, 3_i8, 4_i8, 5_i8, 6_i8], 'id map preserves irregular identical mask ids')

    target_mask = source_mask
    target_mask(3, 1) = .false.
    target_mask(1, 2) = .false.
    call submask%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=target_mask)
    call source%gen_id_map(submask, id_map, check_cover=.true.)
    call test%assert_equal(id_map, [1_i8, 0_i8, 0_i8, 2_i8, 3_i8, 4_i8], 'id map writes target ids and zero submask sentinels')
    call submask%gen_id_map(source, sub_to_source, check_fill=.true.)
    call test%assert_equal(sub_to_source, [1_i8, 4_i8, 5_i8, 6_i8], 'id map supports reverse filled-mask mapping')

    target_mask = reshape([.true., .true., .false., &
                           .false., .true., .true., &
                           .false., .false., .true.], [3, 3])
    call overlap%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=target_mask)
    call source%gen_id_map(overlap, id_map)
    call test%assert_equal(id_map, [1_i8, 0_i8, 0_i8, 3_i8, 0_i8, 5_i8], 'id map preserves packed ids across partial overlap')

    target_mask = .true.
    call full%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=target_mask)
    call source%gen_id_map(full, id_map)
    call test%assert_equal(id_map, [1_i8, 3_i8, 4_i8, 5_i8, 8_i8, 9_i8], 'id map reuses caller buffer for full target')

    target_mask = .false.
    call empty%init(nx=3, ny=3, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=target_mask)
    call source%gen_id_map(empty, id_map)
    call test%assert_equal(id_map, [0_i8, 0_i8, 0_i8, 0_i8, 0_i8, 0_i8], 'id map writes zero for empty target mask')
  end subroutine test_gen_id_map

  !> \brief Check area and periodicity.
  subroutine test_area_and_periodicity(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: cart, sph, periodic
    real(dp) :: cs_rad, factor
    real(dp) :: expected_row(2)
    integer(i8) :: i

    call cart%init(nx=2, ny=2, cellsize=10.0_dp, coordsys=cartesian)
    call test%assert_close(cart%cell_area, [(100.0_dp, i=1_i8, cart%ncells)], 1.0e-4_dp, 'cartesian cell area constant')
    call test%assert_close(cart%total_area(), 400.0_dp, 1.0e-4_dp, 'cartesian total area')

    call sph%init(nx=2, ny=2, cellsize=1.0_dp, coordsys=spherical, y_direction=top_down)
    cs_rad = sph%cellsize * deg2rad_dp
    factor = (RadiusEarth_dp * cs_rad) * (RadiusEarth_dp * sin(cs_rad / 2.0_dp) * 2.0_dp)
    expected_row(1) = cos(1.5_dp * deg2rad_dp) * factor
    expected_row(2) = cos(0.5_dp * deg2rad_dp) * factor
    call test%assert_close(sph%cell_area, [expected_row(1), expected_row(1), expected_row(2), expected_row(2)], 1.0e-4_dp, &
      'spherical cell areas vary with latitude')

    call periodic%init(nx=360, ny=1, cellsize=1.0_dp, coordsys=spherical)
    call test%assert_true(periodic%is_periodic(), '360 deg spherical grid detected as periodic')
    call test%assert_false(cart%is_periodic(), 'cartesian grid not periodic')
  end subroutine test_area_and_periodicity

  !> \brief Check grid matching with and without auxiliary coordinates.
  subroutine test_is_matching(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: base, same, diff_coordsys, diff_shape, diff_ncells, diff_ydir, diff_float
    type(grid_t) :: masked_a, masked_b, masked_flip, aux_same, aux_diff, aux_flip, aux_alloc, vert_same, vert_diff
    logical :: mask_a(2, 2), mask_b(2, 2)

    call base%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)

    same = base
    call test%assert_true(base%is_matching(same), 'identical grids match by default')

    call diff_coordsys%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=spherical, y_direction=bottom_up)
    call test%assert_false(base%is_matching(diff_coordsys), 'coordsys mismatch returns false')

    call diff_shape%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)
    call test%assert_false(base%is_matching(diff_shape), 'axis size mismatch returns false')

    mask_a = reshape([.true., .false., .true., .true.], [2, 2])
    call diff_ncells%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, mask=mask_a, y_direction=bottom_up)
    call test%assert_false(base%is_matching(diff_ncells), 'ncells mismatch returns false')

    call diff_ydir%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=top_down)
    call test%assert_false(base%is_matching(diff_ydir), 'y direction mismatch returns false')
    call test%assert_true(base%is_matching(diff_ydir, compare_y_direction=.false.), 'y direction comparison can be disabled')

    diff_float = base
    diff_float%xllcorner = diff_float%xllcorner + 5.0e-8_dp
    call test%assert_true(base%is_matching(diff_float), 'default tolerance accepts small metadata differences')
    call test%assert_false(base%is_matching(diff_float, tol=1.0e-9_dp), 'tight tolerance rejects small metadata differences')

    mask_b = reshape([.true., .true., .false., .true.], [2, 2])
    call masked_a%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, mask=mask_a, y_direction=bottom_up)
    call masked_b%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, mask=mask_b, y_direction=bottom_up)
    call test%assert_equal(masked_a%ncells, masked_b%ncells, 'masked test grids keep the same number of cells')
    call test%assert_false(masked_a%is_matching(masked_b), 'mask differences are part of matching')
    call test%assert_true(masked_a%is_matching(masked_b, compare_mask=.false.), 'mask comparison can be disabled')
    call test%assert_true(base%is_matching(diff_ncells, compare_mask=.false.), 'ncells is ignored when mask comparison is disabled')
    call test%assert_true(diff_ydir%is_matching(diff_ncells, compare_mask=.false., compare_y_direction=.false.), &
      'mask and y direction comparisons can be disabled independently')

    call masked_flip%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=1.0_dp, cellsize=2.0_dp, &
                          coordsys=cartesian, mask=mask_a(:, 2:1:-1), y_direction=top_down)
    call test%assert_true(masked_a%is_matching(masked_flip, compare_y_direction=.false.), &
      'mask comparison maps physically corresponding rows for opposite y directions')

    aux_same = base
    allocate(aux_same%lat(2, 2), aux_same%lon(2, 2))
    aux_same%lat = reshape([50.0_dp, 50.1_dp, 50.2_dp, 50.3_dp], [2, 2])
    aux_same%lon = reshape([10.0_dp, 10.1_dp, 10.2_dp, 10.3_dp], [2, 2])

    aux_diff = aux_same
    call test%assert_true(aux_same%is_matching(aux_diff, aux=.true.), 'equal aux coordinates match when requested')
    aux_diff%lat(1, 1) = aux_diff%lat(1, 1) + 1.0e-3_dp
    call test%assert_true(aux_same%is_matching(aux_diff), 'aux coordinates are ignored by default')
    call test%assert_false(aux_same%is_matching(aux_diff, aux=.true.), 'aux coordinate differences fail when requested')

    aux_alloc = base
    allocate(aux_alloc%lat(2, 2), aux_alloc%lon(2, 2))
    aux_alloc%lat = aux_same%lat
    aux_alloc%lon = aux_same%lon
    call test%assert_false(base%is_matching(aux_alloc, aux=.true.), 'aux coordinate allocation mismatch returns false')

    vert_same = aux_same
    call vert_same%estimate_aux_vertices()
    vert_diff = vert_same
    call test%assert_true(vert_same%is_matching(vert_diff, aux=.true.), 'equal aux vertices match when requested')
    vert_diff%lat_vertices(1, 1) = vert_diff%lat_vertices(1, 1) + 1.0e-3_dp
    call test%assert_false(vert_same%is_matching(vert_diff, aux=.true.), 'aux vertex differences fail when requested')
    call test%assert_false(aux_same%is_matching(vert_same, aux=.true.), 'aux vertex allocation mismatch returns false')

    aux_flip = vert_same
    aux_flip%y_direction = top_down
    aux_flip%lat = aux_flip%lat(:, 2:1:-1)
    aux_flip%lon = aux_flip%lon(:, 2:1:-1)
    aux_flip%lat_vertices = aux_flip%lat_vertices(:, 3:1:-1)
    aux_flip%lon_vertices = aux_flip%lon_vertices(:, 3:1:-1)
    call test%assert_true(vert_same%is_matching(aux_flip, aux=.true., compare_y_direction=.false.), &
      'aux centers and vertices map physically corresponding rows for opposite y directions')
  end subroutine test_is_matching

  !> \brief Check gap masks.
  subroutine test_gap_masks(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: fine_cover, coarse_cover, fine_fill, coarse_fill, coarse_inactive, fine_top, coarse_bottom
    logical :: fine_mask(4, 2), coarse_mask(2, 1)
    logical :: fine_top_mask(2, 4), coarse_bottom_mask(1, 2)
    logical, allocatable :: uncovered(:, :), unfilled(:, :)
    logical :: expected_fine(4, 2), expected_coarse(2, 1), expected_opposite(1, 2)

    fine_mask = .true.
    coarse_mask = reshape([.true., .false.], [2, 1])
    call fine_cover%init(nx=4, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=fine_mask)
    call coarse_cover%init(nx=2, ny=1, cellsize=2.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=coarse_mask)

    call fine_cover%uncovered_mask(coarse_cover, uncovered)
    expected_fine = .false.
    expected_fine(3:4, :) = .true.
    call test%assert_equal(uncovered, expected_fine, 'uncovered_mask returns active fine cells below inactive coarse cells')

    fine_mask = .false.
    fine_mask(1:2, :) = .true.
    call fine_fill%init(nx=4, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=fine_mask)
    coarse_mask = .true.
    call coarse_fill%init(nx=2, ny=1, cellsize=2.0_dp, coordsys=cartesian, y_direction=bottom_up, mask=coarse_mask)

    call coarse_fill%unfilled_mask(fine_fill, unfilled)
    expected_coarse = .false.
    expected_coarse(2, 1) = .true.
    call test%assert_equal(unfilled, expected_coarse, 'unfilled_mask returns active coarse cells without active fine subcells')

    coarse_mask = reshape([.true., .false.], [2, 1])
    call coarse_inactive%init(nx=2, ny=1, cellsize=2.0_dp, coordsys=cartesian, &
                              y_direction=bottom_up, mask=coarse_mask)
    call coarse_inactive%unfilled_mask(fine_fill, unfilled)
    expected_coarse = .false.
    call test%assert_equal(unfilled, expected_coarse, 'unfilled_mask ignores inactive coarse cells')

    fine_top_mask = .false.
    fine_top_mask(:, 1:2) = .true.
    coarse_bottom_mask = .true.
    call fine_top%init(nx=2, ny=4, cellsize=1.0_dp, coordsys=cartesian, y_direction=top_down, mask=fine_top_mask)
    call coarse_bottom%init(nx=1, ny=2, cellsize=2.0_dp, coordsys=cartesian, &
                            y_direction=bottom_up, mask=coarse_bottom_mask)

    call coarse_bottom%unfilled_mask(fine_top, unfilled)
    expected_opposite = .false.
    expected_opposite(1, 1) = .true.
    call test%assert_equal(unfilled, expected_opposite, 'unfilled_mask maps opposite y-axis directions')
  end subroutine test_gap_masks

  !> \brief Check closest cell and distance.
  subroutine test_closest_cell_and_distance(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(2)
    integer(i8) :: cid
    real(dp) :: d

    call grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, coordsys=cartesian, y_direction=bottom_up)

    coords = [1.0_dp, 1.0_dp] ! center of cell (1,1)
    cid = grid%closest_cell_id(coords)
    call test%assert_equal(cid, 1_i8, 'closest cell at center of first cell')

    coords = [3.1_dp, 0.1_dp] ! closer to (2,1)
    cid = grid%closest_cell_id(coords)
    call test%assert_equal(cid, 2_i8, 'closest cell near (2,1)')

    ! trigger spherical distance helper
    d = dist_latlon(0.0_dp, 0.0_dp, 0.0_dp, 1.0_dp)
    call test%assert_greater(d, 0.0_dp, 'distance between distinct points is positive')
    call test%assert_close(dist_latlon(0.0_dp, 0.0_dp, 0.0_dp, 360.0_dp), 0.0_dp, 1.0e-12_dp)
    d = dist_latlon(0.0_dp, 0.0_dp, 0.0_dp, 180.0_dp)
    call test%assert_close(d, RadiusEarth_dp * acos(-1.0_dp), 1.0e-6_dp)
    d = dist_latlon(50.0_dp, 10.0_dp, 50.0_dp + 5.0e-6_dp / (RadiusEarth_dp * deg2rad_dp), 10.0_dp)
    call test%assert_close(d, 5.0e-6_dp, 2.0e-9_dp, 'great-circle distance resolves micrometre separations')
  end subroutine test_closest_cell_and_distance

  !> \brief Check closest cell exact cartesian batch.
  subroutine test_closest_cell_exact_cartesian_batch(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(3, 2)
    real(dp) :: query(2), coords(3, 2)
    integer(i8) :: cid, cids(3)

    mask = reshape([.true., .false., .true., .true., .false., .true.], [3, 2])
    call grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, mask=mask, y_direction=bottom_up)

    query = [2.1_dp, 0.6_dp]
    cid = grid%closest_cell_id(query)
    call test%assert_equal(cid, 2_i8, 'exact lookup skips masked nearest-axis cell and finds the nearest active neighbor')

    coords(1,:) = [2.1_dp, 0.6_dp]
    coords(2,:) = [2.1_dp, 2.1_dp]
    coords(3,:) = [2.5_dp, 1.0_dp]
    cids = grid%closest_cell_id(coords)

    call test%assert_equal(cids, [2_i8, 4_i8, 2_i8], 'batched exact lookup preserves scalar masked and tie behavior')
  end subroutine test_closest_cell_exact_cartesian_batch

  !> \brief Check closest cell exact sparse rows.
  subroutine test_closest_cell_exact_sparse_rows(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(5, 5)
    real(dp) :: coords(2, 2)
    integer(i8) :: cids(2)

    mask = .false.
    mask(3, 1) = .true.
    mask(2, 4) = .true.
    mask(4, 5) = .true.
    call grid%init(nx=5, ny=5, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, mask=mask, y_direction=bottom_up)

    coords(1,:) = [2.1_dp, 2.6_dp]
    coords(2,:) = [3.5_dp, 3.5_dp]
    cids = grid%closest_cell_id(coords)

    call test%assert_equal(cids, [2_i8, 3_i8], 'exact row search crosses empty rows and still finds the nearest active cell')
  end subroutine test_closest_cell_exact_sparse_rows

  !> \brief Check closest cell exact spherical.
  subroutine test_closest_cell_exact_spherical(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(360, 3)
    real(dp) :: coords(3, 2)
    integer(i8) :: cids(3)

    mask = .false.
    mask(1, 1) = .true.
    mask(360, 1) = .true.
    mask(180, 3) = .true.
    call grid%init(nx=360, ny=3, xllcorner=0.0_dp, yllcorner=-1.5_dp, cellsize=1.0_dp, &
      coordsys=spherical, mask=mask, y_direction=bottom_up)

    coords(1,:) = [-0.1_dp, -1.0_dp]
    coords(2,:) = [360.0_dp, -1.0_dp]
    coords(3,:) = [180.2_dp, 0.0_dp]
    cids = grid%closest_cell_id(coords)

    call test%assert_equal(cids, [2_i8, 1_i8, 3_i8], 'exact spherical lookup handles dateline wrap and masked nearest rows')
  end subroutine test_closest_cell_exact_spherical

  !> \brief Check closest cell regular cartesian boundaries.
  subroutine test_closest_cell_regular_cartesian_boundaries(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: bottom_grid, top_grid, sparse_grid
    logical :: mask(2, 2)
    real(dp) :: coords(9, 2), masked_coords(1, 2)
    integer(i8) :: ids(9)

    call bottom_grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)
    call top_grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=top_down)

    coords(1,:) = [2.0_dp, 1.0_dp]
    coords(2,:) = [2.0_dp + 0.2e-6_dp, 1.0_dp]
    coords(3,:) = [2.0_dp + 5.0e-6_dp, 1.0_dp]
    coords(4,:) = [1.0_dp, 2.0_dp]
    coords(5,:) = [1.0_dp, 2.0_dp + 5.0e-6_dp]
    coords(6,:) = [0.0_dp, 0.0_dp]
    coords(7,:) = [4.0_dp, 4.0_dp]
    coords(8,:) = [1.0_dp, 2.0_dp - 5.0e-6_dp]
    coords(9,:) = [2.0_dp + 0.4e-6_dp, 2.0_dp + 0.4e-6_dp]

    ids = bottom_grid%closest_cell_id(coords)
    call test%assert_equal(ids, [1_i8, 1_i8, 2_i8, 1_i8, 3_i8, 1_i8, 4_i8, 1_i8, 2_i8], 'Cartesian metre ties')
    ids = top_grid%closest_cell_id(coords)
    call test%assert_equal(ids, [3_i8, 3_i8, 4_i8, 1_i8, 1_i8, 3_i8, 2_i8, 3_i8, 1_i8], 'top-down Cartesian ids')

    mask = .true.
    mask(2, 1) = .false.
    call sparse_grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, mask=mask, y_direction=bottom_up)
    masked_coords(1,:) = [3.0_dp, 1.0_dp]
    call test%assert_equal(sparse_grid%closest_cell_id(masked_coords(1,:)), 1_i8, 'nearest skips masked cell')
    call test%assert_equal(sparse_grid%closest_cell_id_by_axes(masked_coords), [nodata_i8], 'masked axis cell')
  end subroutine test_closest_cell_regular_cartesian_boundaries

  !> \brief Check closest cell regular spherical boundaries.
  subroutine test_closest_cell_regular_spherical_boundaries(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: bottom_grid, top_grid
    real(dp), parameter :: cellsize = 1.0_dp / 1200.0_dp
    real(dp) :: coords(6, 2), boundary, micron_deg
    integer(i8) :: ids(6), axis_ids(6)

    boundary = 50.0_dp + cellsize
    micron_deg = 1.0e-6_dp / (RadiusEarth_dp * deg2rad_dp)
    coords(:,1) = 10.0_dp + 0.5_dp * cellsize
    coords(:,2) = [boundary, boundary + 0.2_dp * micron_deg, boundary + 5.0_dp * micron_deg, &
                   boundary - 5.0_dp * micron_deg, 50.0_dp, 50.0_dp + 2.0_dp * cellsize]

    call bottom_grid%init(nx=1, ny=2, xllcorner=10.0_dp, yllcorner=50.0_dp, cellsize=cellsize, &
      coordsys=spherical, y_direction=bottom_up)
    ids = bottom_grid%closest_cell_id(coords)
    call test%assert_equal(ids, [1_i8, 1_i8, 2_i8, 1_i8, 1_i8, 2_i8], 'spherical micrometre ties')
    axis_ids = bottom_grid%closest_cell_id_by_axes(coords)
    call test%assert_equal(axis_ids(2:3), [2_i8, 2_i8], 'axis lookup selects the containing northern row')

    call top_grid%init(nx=1, ny=2, xllcorner=10.0_dp, yllcorner=50.0_dp, cellsize=cellsize, &
      coordsys=spherical, y_direction=top_down)
    ids = top_grid%closest_cell_id(coords)
    call test%assert_equal(ids, [1_i8, 1_i8, 1_i8, 2_i8, 2_i8, 1_i8], 'top-down spherical ties')
    axis_ids = top_grid%closest_cell_id_by_axes(coords)
    call test%assert_equal(axis_ids(3:4), [1_i8, 2_i8], 'axis lookup retains top-down containment')
  end subroutine test_closest_cell_regular_spherical_boundaries

  !> \brief Check closest cell regular periodic sparse.
  subroutine test_closest_cell_regular_periodic_sparse(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(360, 2)
    real(dp) :: coords(5, 2), masked_coords(1, 2)
    integer(i8) :: ids(5)

    mask = .false.
    mask(1, 1) = .true.
    mask(360, 1) = .true.
    mask(1, 2) = .true.
    call grid%init(nx=360, ny=2, xllcorner=0.0_dp, yllcorner=-1.0_dp, cellsize=1.0_dp, &
      coordsys=spherical, mask=mask, y_direction=bottom_up)

    coords(1,:) = [0.0_dp, -0.5_dp]
    coords(2,:) = [360.0_dp, -0.5_dp]
    coords(3,:) = [359.5_dp, -0.5_dp]
    coords(4,:) = [0.5_dp, -1.0_dp]
    coords(5,:) = [0.5_dp, 1.0_dp]
    ids = grid%closest_cell_id(coords)
    call test%assert_equal(ids, [1_i8, 1_i8, 2_i8, 1_i8, 3_i8], 'periodic sparse-grid edges')

    masked_coords(1,:) = [359.5_dp, 0.5_dp]
    call test%assert_equal(grid%closest_cell_id_by_axes(masked_coords), [nodata_i8], 'periodic masked axis cell')
    call test%assert_equal(grid%closest_cell_id(masked_coords(1,:)), 3_i8, 'periodic nearest active cell')
  end subroutine test_closest_cell_regular_periodic_sparse

  !> \brief Check closest cell regular spherical reference.
  subroutine test_closest_cell_regular_spherical_reference(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grids(6)
    type(grid_t), pointer :: grid
    logical :: mask(7, 5)
    real(dp) :: coords(30, 2), xll, yll, cellsize, best, candidate, tolerance
    integer(i8) :: expected(30), actual(30), k, seed
    integer(i4) :: variant, i, j, iq, y_direction

    seed = 87123_i8
    do variant = 1_i4, 6_i4
      select case ((variant + 1_i4) / 2_i4)
        case (1_i4)
          cellsize = 1.0_dp / 1200.0_dp
          yll = 50.0_dp
        case (2_i4)
          cellsize = 0.1_dp
          yll = -5.0_dp
        case default
          cellsize = 1.0_dp
          yll = -70.0_dp
      end select
      xll = 12.0_dp + 17.0_dp * real(variant, dp)
      y_direction = bottom_up
      if (modulo(variant, 2_i4) == 0_i4) y_direction = top_down
      do j = 1_i4, 5_i4
        do i = 1_i4, 7_i4
          mask(i, j) = modulo(i + 2_i4 * j + variant, 5_i4) /= 0_i4
        end do
      end do
      if (variant >= 5_i4) mask(:, 3) = .false.
      call grids(variant)%init(nx=7, ny=5, xllcorner=xll, yllcorner=yll, cellsize=cellsize, &
        coordsys=spherical, mask=mask, y_direction=y_direction)

      grid => grids(variant)
      do iq = 1_i4, 30_i4
        seed = modulo(1664525_i8 * seed + 1013904223_i8, 2147483647_i8)
        coords(iq, 1) = xll + cellsize * (9.0_dp * real(seed, dp) / 2147483647.0_dp - 1.0_dp)
        seed = modulo(1664525_i8 * seed + 1013904223_i8, 2147483647_i8)
        coords(iq, 2) = yll + cellsize * (7.0_dp * real(seed, dp) / 2147483647.0_dp - 1.0_dp)
        expected(iq) = 0_i8
        best = huge(1.0_dp)
        do k = 1_i8, grid%ncells
          i = grid%cell_ij(k, 1)
          j = grid%cell_ij(k, 2)
          candidate = reference_great_circle(grid%y_center(j), grid%x_center(i), coords(iq, 2), coords(iq, 1))
          tolerance = max(1.0e-12_dp * max(candidate, best), 1.0e-6_dp)
          if (expected(iq) == 0_i8) then
            expected(iq) = k
            best = candidate
          else if (abs(candidate - best) <= tolerance) then
            if (k < expected(iq)) then
              expected(iq) = k
              best = candidate
            end if
          else if (candidate < best) then
            expected(iq) = k
            best = candidate
          end if
        end do
      end do
      actual = grid%closest_cell_id(coords)
      call test%assert_equal(actual, expected, 'regular spherical lookup matches stable brute-force nearest centres')
    end do
  end subroutine test_closest_cell_regular_spherical_reference

  ! Independent stable reference for the regular spherical nearest-cell tests.
  pure real(dp) function reference_great_circle(lat1, lon1, lat2, lon2) result(distance)
    implicit none
    real(dp), intent(in) :: lat1, lon1, lat2, lon2
    real(dp) :: half_dlat, half_dlon, haversine

    half_dlat = 0.5_dp * deg2rad_dp * (lat2 - lat1)
    half_dlon = 0.5_dp * deg2rad_dp * (lon2 - lon1)
    haversine = sin(half_dlat)**2 + cos(deg2rad_dp * lat1) * cos(deg2rad_dp * lat2) * sin(half_dlon)**2
    distance = 2.0_dp * RadiusEarth_dp * asin(sqrt(min(1.0_dp, max(0.0_dp, haversine))))
  end function reference_great_circle

  !> \brief Check closest cell exact aux batch.
  subroutine test_closest_cell_exact_aux_batch(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(3, 2)
    integer(i8) :: brute_ids(3), batch_ids(3), scalar_id
    integer(i8) :: k, iq
    integer(i4) :: i, j
    real(dp) :: best_dist, cand_dist

    call grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)

    allocate(grid%lat(grid%nx, grid%ny))
    allocate(grid%lon(grid%nx, grid%ny))
    grid%lon = reshape([10.0_dp, 12.0_dp, 14.0_dp, 10.2_dp, 12.4_dp, 14.8_dp], [3, 2])
    grid%lat = reshape([50.0_dp, 50.3_dp, 49.8_dp, 51.0_dp, 51.2_dp, 50.7_dp], [3, 2])

    coords(1,:) = [12.3_dp, 50.2_dp]
    coords(2,:) = [14.7_dp, 50.8_dp]
    coords(3,:) = [10.1_dp, 51.05_dp]

    do iq = 1_i8, 3_i8
      brute_ids(iq) = 0_i8
      best_dist = huge(1.0_dp)
      do k = 1_i8, grid%ncells
        i = grid%cell_ij(k, 1)
        j = grid%cell_ij(k, 2)
        cand_dist = dist_latlon(grid%lat(i, j), grid%lon(i, j), coords(iq, 2), coords(iq, 1))
        if (brute_ids(iq) < 1_i8 .or. cand_dist < best_dist .or. &
            (abs(cand_dist - best_dist) < 1.0e-12_dp .and. k < brute_ids(iq))) then
          brute_ids(iq) = k
          best_dist = cand_dist
        end if
      end do
    end do

    batch_ids = grid%closest_cell_id(coords, use_aux=.true.)
    call test%assert_equal(batch_ids, brute_ids, 'batched aux exact lookup matches brute-force great-circle distances')

    do iq = 1_i8, 3_i8
      scalar_id = grid%closest_cell_id(coords(iq, :), use_aux=.true.)
      call test%assert_equal(scalar_id, brute_ids(iq), 'scalar aux exact lookup matches the batched aux path')
    end do
  end subroutine test_closest_cell_exact_aux_batch

  !> \brief Check closest cell exact wide grid.
  subroutine test_closest_cell_exact_wide_grid(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(3, 2)
    integer(i8) :: cids(3)

    call grid%init(nx=200000, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)

    coords(1,:) = [100000.0_dp, 0.5_dp]
    coords(2,:) = [200000.0_dp, 1.5_dp]
    coords(3,:) = [0.0_dp, 0.5_dp]
    cids = grid%closest_cell_id(coords)

    call test%assert_equal(cids, [100000_i8, 400000_i8, 1_i8], &
      'exact lookup handles wide regular grids without full active-cell temporaries')
  end subroutine test_closest_cell_exact_wide_grid

  !> \brief Check build spatial index.
  subroutine test_build_spatial_index(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: cart_grid, sph_grid, aux_grid
    type(spatial_index_t) :: index
    logical :: mask(3, 2), sph_mask(360, 3)
    real(dp) :: cart_coords(3, 2), sph_coords(3, 2), aux_coords(3, 2)
    integer(i8) :: index_ids(3), grid_ids(3)
    integer(i8) :: brute_ids(3), k, iq
    integer(i4) :: i, j
    real(dp) :: best_dist, cand_dist

    mask = reshape([.true., .false., .true., .true., .false., .true.], [3, 2])
    call cart_grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, mask=mask, y_direction=bottom_up)

    cart_coords(1,:) = [2.1_dp, 0.6_dp]
    cart_coords(2,:) = [2.1_dp, 2.1_dp]
    cart_coords(3,:) = [2.5_dp, 1.0_dp]
    grid_ids = cart_grid%closest_cell_id(cart_coords)
    call cart_grid%build_spatial_index(index)
    index_ids = index%nearest_ids(cart_coords)
    call test%assert_equal(index_ids, grid_ids, 'cartesian grid builder matches exact nearest active cell ids')

    sph_mask = .false.
    sph_mask(1, 1) = .true.
    sph_mask(360, 1) = .true.
    sph_mask(180, 3) = .true.
    call sph_grid%init(nx=360, ny=3, xllcorner=0.0_dp, yllcorner=-1.5_dp, cellsize=1.0_dp, &
      coordsys=spherical, mask=sph_mask, y_direction=bottom_up)

    sph_coords(1,:) = [-0.1_dp, -1.0_dp]
    sph_coords(2,:) = [360.0_dp, -1.0_dp]
    sph_coords(3,:) = [180.2_dp, 0.0_dp]
    grid_ids = sph_grid%closest_cell_id(sph_coords)
    call sph_grid%build_spatial_index(index)
    index_ids = index%nearest_ids_lonlat(sph_coords)
    call test%assert_equal(index_ids, grid_ids, 'spherical grid builder handles dateline wrap like exact lookup')

    call aux_grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)
    allocate(aux_grid%lat(aux_grid%nx, aux_grid%ny))
    allocate(aux_grid%lon(aux_grid%nx, aux_grid%ny))
    aux_grid%lon = reshape([10.0_dp, 12.0_dp, 14.0_dp, 10.2_dp, 12.4_dp, 14.8_dp], [3, 2])
    aux_grid%lat = reshape([50.0_dp, 50.3_dp, 49.8_dp, 51.0_dp, 51.2_dp, 50.7_dp], [3, 2])

    aux_coords(1,:) = [12.3_dp, 50.2_dp]
    aux_coords(2,:) = [14.7_dp, 50.8_dp]
    aux_coords(3,:) = [10.1_dp, 51.05_dp]

    do iq = 1_i8, 3_i8
      brute_ids(iq) = 0_i8
      best_dist = huge(1.0_dp)
      do k = 1_i8, aux_grid%ncells
        i = aux_grid%cell_ij(k, 1)
        j = aux_grid%cell_ij(k, 2)
        cand_dist = dist_latlon(aux_grid%lat(i, j), aux_grid%lon(i, j), aux_coords(iq, 2), aux_coords(iq, 1))
        if (brute_ids(iq) < 1_i8 .or. cand_dist < best_dist .or. &
            (abs(cand_dist - best_dist) < 1.0e-12_dp .and. k < brute_ids(iq))) then
          brute_ids(iq) = k
          best_dist = cand_dist
        end if
      end do
    end do

    call aux_grid%build_spatial_index(index, use_aux=.true.)
    index_ids = index%nearest_ids_lonlat(aux_coords)
    call test%assert_equal(index_ids, brute_ids, 'aux grid builder matches brute-force great-circle lookup')
  end subroutine test_build_spatial_index

  !> \brief Check cell membership at grid boundaries.
  subroutine test_in_cell(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: cart_grid, sph_grid, aux_grid

    call cart_grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)
    call test%assert_close(cart_grid%x_center(1_i4), 0.5_dp, 1.0e-12_dp, 'x_center returns the regular cell center')
    call test%assert_close(cart_grid%y_center(2_i4), 1.5_dp, 1.0e-12_dp, 'y_center returns the regular cell center')
    call test%assert_true(cart_grid%in_cell(1_i4, 1_i4, 0.5_dp, 0.5_dp), 'cartesian cell contains its center')
    call test%assert_true(cart_grid%in_cell(1_i4, 1_i4, 0.0_dp, 0.0_dp), 'cartesian cell includes lower-left boundary')
    call test%assert_false(cart_grid%in_cell(1_i4, 1_i4, 1.5_dp, 0.5_dp), 'cartesian cell excludes outside point')
    call test%assert_false(cart_grid%in_cell(0_i4, 1_i4, 0.5_dp, 0.5_dp), 'out-of-range i returns false')

    call sph_grid%init(nx=360, ny=1, xllcorner=0.0_dp, yllcorner=-0.5_dp, cellsize=1.0_dp, &
      coordsys=spherical, y_direction=bottom_up)
    call test%assert_close(sph_grid%normalize_longitude_near_domain(-360.0_dp), 0.0_dp, 1.0e-12_dp, &
      'longitude normalization maps equivalent values close to the domain')
    call test%assert_close(sph_grid%map_longitude_for_domain(360.0_dp), 360.0_dp, 1.0e-12_dp, &
      'longitude mapping preserves the periodic upper boundary')
    call test%assert_close(sph_grid%map_longitude_for_domain(720.0_dp), 360.0_dp, 1.0e-12_dp, &
      'longitude mapping preserves repeated periodic upper-bound ties')
    call test%assert_true(sph_grid%in_cell(360_i4, 1_i4, 360.0_dp, 0.0_dp), &
      'periodic spherical upper boundary belongs to last cell')
    call test%assert_false(sph_grid%in_cell(1_i4, 1_i4, 360.0_dp, 0.0_dp), &
      'periodic spherical upper boundary does not belong to first cell')
    call test%assert_true(sph_grid%in_cell(1_i4, 1_i4, -360.0_dp, 0.0_dp), &
      'equivalent spherical longitudes normalize into the domain')

    call aux_grid%init(nx=1, ny=1, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)
    allocate(aux_grid%lat_vertices(2, 2), aux_grid%lon_vertices(2, 2))
    aux_grid%lat_vertices = reshape([0.0_dp, 0.0_dp, 1.0_dp, 1.0_dp], [2, 2])
    aux_grid%lon_vertices = reshape([179.0_dp, -179.0_dp, 179.0_dp, -179.0_dp], [2, 2])
    call test%assert_true(aux_grid%in_cell(1_i4, 1_i4, -179.5_dp, 0.5_dp, aux=.true.), &
      'aux quadrilateral handles dateline-adjacent cells')
    call test%assert_true(aux_grid%in_cell(1_i4, 1_i4, 179.0_dp, 1.0_dp, aux=.true.), &
      'aux quadrilateral includes edge and vertex hits')
    call test%assert_false(aux_grid%in_cell(1_i4, 1_i4, -177.0_dp, 0.5_dp, aux=.true.), 'aux quadrilateral excludes outside points')
  end subroutine test_in_cell

  !> \brief Check closest cell by axes.
  subroutine test_closest_cell_by_axes(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(3,2)
    real(dp) :: coords(3,2)
    integer(i8) :: cids(3)

    mask = reshape([.true., .false., .true., .true., .true., .true.], [3,2])
    call grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, mask=mask, y_direction=top_down)

    coords(1,:) = [1.2_dp, 2.9_dp]
    coords(2,:) = [3.1_dp, 2.8_dp]
    coords(3,:) = [5.1_dp, 1.2_dp]
    cids = grid%closest_cell_id_by_axes(coords)

    call test%assert_equal(cids, [1_i8, nodata_i8, 5_i8], 'axis-based lookup returns cell ids and nodata for masked cells')
  end subroutine test_closest_cell_by_axes

  !> \brief Check closest cell by axes boundaries.
  subroutine test_closest_cell_by_axes_boundaries(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(4,2)
    integer(i8) :: cids(4)

    call grid%init(nx=3, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)

    coords(1,:) = [2.0_dp, 1.0_dp]
    coords(2,:) = [4.0_dp, 1.0_dp]
    coords(3,:) = [1.0_dp, 2.0_dp]
    coords(4,:) = [6.0_dp, 4.0_dp]
    cids = grid%closest_cell_id_by_axes(coords)

    call test%assert_equal(cids, [1_i8, 2_i8, 1_i8, 6_i8], 'axis-based lookup preserves lower-index ties and edge clamping')
  end subroutine test_closest_cell_by_axes_boundaries

  !> \brief Check closest cell by axes top down.
  subroutine test_closest_cell_by_axes_top_down(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(3,2)
    integer(i8) :: cids(3)

    call grid%init(nx=2, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=2.0_dp, &
      coordsys=cartesian, y_direction=top_down)

    coords(1,:) = [1.0_dp, 2.0_dp]
    coords(2,:) = [1.0_dp, 0.0_dp]
    coords(3,:) = [3.0_dp, 4.0_dp]
    cids = grid%closest_cell_id_by_axes(coords)

    call test%assert_equal(cids, [1_i8, 3_i8, 2_i8], 'axis-based lookup respects top_down y indexing')
  end subroutine test_closest_cell_by_axes_top_down

  !> \brief Check closest cell by axes spherical.
  subroutine test_closest_cell_by_axes_spherical(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: global_grid, regional_grid
    real(dp) :: global_coords(6,2), regional_coords(3,2)
    integer(i8) :: global_ids(6), regional_ids(3)
    integer(i8) :: global_expected(6), regional_expected(3)

    call global_grid%init(nx=360, ny=1, xllcorner=0.0_dp, yllcorner=-0.5_dp, cellsize=1.0_dp, &
      coordsys=spherical, y_direction=bottom_up)

    global_coords(1,:) = [0.5_dp, 0.0_dp]
    global_coords(2,:) = [359.5_dp, 0.0_dp]
    global_coords(3,:) = [360.5_dp, 0.0_dp]
    global_coords(4,:) = [720.5_dp, 0.0_dp]
    global_coords(5,:) = [-359.5_dp, 0.0_dp]
    global_coords(6,:) = [-180.5_dp, 0.0_dp]
    global_ids = global_grid%closest_cell_id_by_axes(global_coords)
    global_expected = [1_i8, 360_i8, 1_i8, 1_i8, 1_i8, 180_i8]

    call test%assert_equal(global_ids, global_expected, 'spherical lookup normalizes longitude conventions for interior points')

    call regional_grid%init(nx=10, ny=1, xllcorner=10.0_dp, yllcorner=-0.5_dp, cellsize=1.0_dp, &
      coordsys=spherical, y_direction=bottom_up)

    regional_coords(1,:) = [370.5_dp, 0.0_dp]
    regional_coords(2,:) = [349.5_dp, 0.0_dp]
    regional_coords(3,:) = [29.5_dp, 0.0_dp]
    regional_ids = regional_grid%closest_cell_id_by_axes(regional_coords)
    regional_expected = [1_i8, 1_i8, 10_i8]

    call test%assert_equal(regional_ids, regional_expected, &
      'regional spherical lookup normalizes longitude but still clamps to the nearest domain edge')
  end subroutine test_closest_cell_by_axes_spherical

  !> \brief Check closest cell by axes wide grid.
  subroutine test_closest_cell_by_axes_wide_grid(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: coords(3,2)
    integer(i8) :: cids(3)

    call grid%init(nx=200000, ny=2, xllcorner=0.0_dp, yllcorner=0.0_dp, cellsize=1.0_dp, &
      coordsys=cartesian, y_direction=bottom_up)

    coords(1,:) = [100000.0_dp, 0.5_dp]
    coords(2,:) = [200000.0_dp, 1.5_dp]
    coords(3,:) = [0.0_dp, 0.5_dp]
    cids = grid%closest_cell_id_by_axes(coords)

    call test%assert_equal(cids, [100000_i8, 400000_i8, 1_i8], 'axis-based lookup scales to wide grids without axis temporaries')
  end subroutine test_closest_cell_by_axes_wide_grid

  !> \brief Check aux vertices and bounds.
  subroutine test_aux_vertices_and_bounds(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp), allocatable :: latb(:,:,:), lonb(:,:,:)

    call grid%init(nx=2, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    allocate(grid%lat(2,2))
    allocate(grid%lon(2,2))
    grid%lat = reshape([0.0_dp, 0.0_dp, 1.0_dp, 1.0_dp], [2,2])
    grid%lon = reshape([0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp], [2,2])

    call grid%estimate_aux_vertices()
    call test%assert_true(grid%has_aux_vertices(), 'aux vertices estimated')

    latb = grid%lat_bounds()
    lonb = grid%lon_bounds()
    call test%assert_close(latb(1,1,1), -0.5_dp, 1.0e-4_dp)
    call test%assert_close(latb(3,2,2), 1.5_dp, 1.0e-4_dp)
    call test%assert_close(lonb(2,1,1), 0.5_dp, 1.0e-4_dp)
    call test%assert_close(lonb(4,1,2), -0.5_dp, 1.0e-4_dp)
  end subroutine test_aux_vertices_and_bounds

  !> \brief Check data container move and deallocate.
  subroutine test_data_container_move_and_deallocate(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(data_t) :: data
    integer(i4), allocatable :: di4(:,:)
    real(dp), allocatable :: ddp(:,:)
    integer(i1), allocatable :: di1(:,:)
    integer(i2), allocatable :: di2(:,:)
    integer(i8), allocatable :: di8(:,:)
    real(sp), allocatable :: dsp(:,:)

    data%dtype = "i32"
    allocate(data%data_i4(1,1), source=42_i4)
    call data%move(di4)
    call test%assert_equal(di4(1,1), 42_i4)
    call data%deallocate()

    data%dtype = "f64"
    allocate(data%data_dp(1,1), source=2.5_dp)
    call data%move(ddp)
    call test%assert_close(ddp(1,1), 2.5_dp, 1.0e-4_dp)
    call data%deallocate()

    data%dtype = "i8"
    allocate(data%data_i1(1,1), source=7_i1)
    call data%move(di1)
    call test%assert_equal(di1(1,1), 7_i1)

    data%dtype = "i16"
    allocate(data%data_i2(1,1), source=8_i2)
    call data%move(di2)
    call test%assert_equal(di2(1,1), 8_i2)

    data%dtype = "i64"
    allocate(data%data_i8(1,1), source=9_i8)
    call data%move(di8)
    call test%assert_equal(di8(1,1), 9_i8)

    data%dtype = "f32"
    allocate(data%data_sp(1,1), source=1.5_sp)
    call data%move(dsp)
    call test%assert_close(dsp(1,1), 1.5_sp, 1.0e-6_sp)
    call data%deallocate()
  end subroutine test_data_container_move_and_deallocate

  !> \brief Check the grid derivation entry points.
  subroutine test_gen_grid_variants(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: base, coarse, fine

    call base%init(nx=4, ny=4, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    call base%gen_grid(coarse, upscaling_factor=2, estimate_area=.true., area_method=area_full)
    call test%assert_equal(coarse%nx, 2)
    call test%assert_equal(coarse%ny, 2)
    call test%assert_close(coarse%cellsize, 2.0_dp, 1.0e-4_dp)

    call base%gen_grid(fine, downscaling_factor=2, estimate_area=.true., area_method=area_count)
    call test%assert_equal(fine%nx, 8)
    call test%assert_equal(fine%ny, 8)
    call test%assert_close(fine%cellsize, 0.5_dp, 1.0e-4_dp)
  end subroutine test_gen_grid_variants

  !> \brief Check pack unpack variants.
  subroutine test_pack_unpack_variants(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    logical :: mask(3,2)
    real(sp) :: rsp(3,2)
    real(dp) :: rdp(3,2)
    integer(i1) :: di1(3,2)
    integer(i2) :: di2(3,2)
    integer(i4) :: di4(3,2)
    integer(i8) :: di8(3,2)
    logical :: dlgt(3,2)
    real(sp), allocatable :: pack_sp(:)
    real(dp), allocatable :: pack_dp(:)
    integer(i1), allocatable :: pack_i1(:)
    integer(i2), allocatable :: pack_i2(:)
    integer(i4), allocatable :: pack_i4(:)
    integer(i8), allocatable :: pack_i8(:)
    logical, allocatable :: pack_lgt(:)
    real(sp), allocatable :: out_sp(:)
    real(dp), allocatable :: out_dp(:)
    integer(i1), allocatable :: out_i1(:)
    integer(i2), allocatable :: out_i2(:)
    integer(i4), allocatable :: out_i4(:)
    integer(i8), allocatable :: out_i8(:)
    logical, allocatable :: out_lgt(:)
    real(sp), allocatable :: up_sp(:,:)
    real(dp), allocatable :: up_dp(:,:)
    integer(i1), allocatable :: up_i1(:,:)
    integer(i2), allocatable :: up_i2(:,:)
    integer(i4), allocatable :: up_i4(:,:)
    integer(i8), allocatable :: up_i8(:,:)
    logical, allocatable :: up_lgt(:,:)
    integer(i4) :: nc

    mask = reshape([.true., .false., .true., .true., .true., .false.], [3, 2])
    call grid%init(nx=3, ny=2, cellsize=1.0_dp, coordsys=cartesian, mask=mask, y_direction=bottom_up)
    nc = grid%ncells

    rsp = reshape([1.0_sp, 2.0_sp, 3.0_sp, 4.0_sp, 5.0_sp, 6.0_sp], [3,2])
    rdp = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp], [3,2])
    di1 = int(rsp, i1)
    di2 = int(rsp, i2)
    di4 = int(rsp, i4)
    di8 = int(rsp, i8)
    dlgt = reshape([.true., .false., .false., .true., .false., .true.], [3,2])

    pack_sp = grid%pack(rsp)
    pack_dp = grid%pack(rdp)
    pack_i1 = grid%pack(di1)
    pack_i2 = grid%pack(di2)
    pack_i4 = grid%pack(di4)
    pack_i8 = grid%pack(di8)
    pack_lgt = grid%pack(dlgt)
    call test%assert_close(pack_sp, [1.0_sp, 3.0_sp, 4.0_sp, 5.0_sp], 1.0e-6_sp)
    call test%assert_equal(pack_i4, [1_i4, 3_i4, 4_i4, 5_i4])
    call test%assert_equal(pack_lgt, [.true., .false., .true., .false.])

    allocate(out_sp(nc), out_dp(nc), out_i1(nc), out_i2(nc), out_i4(nc), out_i8(nc), out_lgt(nc))
    call grid%pack_into(rsp, out_sp)
    call grid%pack_into(rdp, out_dp)
    call grid%pack_into(di1, out_i1)
    call grid%pack_into(di2, out_i2)
    call grid%pack_into(di4, out_i4)
    call grid%pack_into(di8, out_i8)
    call grid%pack_into(dlgt, out_lgt)
    call test%assert_close(out_sp, pack_sp, 1.0e-6_sp)
    call test%assert_equal(out_i8, [1_i8, 3_i8, 4_i8, 5_i8])

    allocate(up_sp(3,2), up_dp(3,2), up_i1(3,2), up_i2(3,2), up_i4(3,2), up_i8(3,2), up_lgt(3,2))
    up_sp = grid%unpack(pack_sp)
    up_dp = grid%unpack(pack_dp)
    up_i1 = grid%unpack(pack_i1)
    up_i2 = grid%unpack(pack_i2)
    up_i4 = grid%unpack(pack_i4)
    up_i8 = grid%unpack(pack_i8)
    up_lgt = grid%unpack(pack_lgt)
    call test%assert_equal(up_sp(2,1), nodata_sp)
    call test%assert_equal(up_i1(3,2), nodata_i1)
    call test%assert_equal(up_i2(3,2), nodata_i2)
    call test%assert_equal(up_i4(2,1), nodata_i4)
    call test%assert_equal(up_i8(2,1), nodata_i8)
    call test%assert_equal(up_lgt(2,1), .false.)

    up_sp = 0.0_sp; up_dp = 0.0_dp
    up_i1 = 0_i1; up_i2 = 0_i2; up_i4 = 0_i4; up_i8 = 0_i8; up_lgt = .false.
    call grid%unpack_into(pack_sp, up_sp)
    call grid%unpack_into(pack_dp, up_dp)
    call grid%unpack_into(pack_i1, up_i1)
    call grid%unpack_into(pack_i2, up_i2)
    call grid%unpack_into(pack_i4, up_i4)
    call grid%unpack_into(pack_i8, up_i8)
    call grid%unpack_into(pack_lgt, up_lgt)
    call test%assert_close(up_dp(1,1), 1.0_dp, 1.0e-4_dp)
    call test%assert_close(up_sp(1,2), 4.0_sp, 1.0e-6_sp)
    call test%assert_equal(up_i4(1,1), 1_i4)
    call test%assert_equal(up_i4(3,1), 3_i4)
    call test%assert_equal(up_lgt(3,2), .false.)
  end subroutine test_pack_unpack_variants

  !> \brief Check upscale and file I/O.
  subroutine test_upscale_and_file_io(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: fine, coarse, restart_grid
    type(NcDataset) :: nc
    type(NcVariable) :: var
    integer(i1), allocatable :: mask_out(:,:)
    real(dp), allocatable :: area_out(:,:)
    integer(i4) :: i, j
    character(len=*), parameter :: nc_path = "tmp_grid_out.nc"
    character(len=*), parameter :: ascii_path = "tmp_dp.asc"
    real(dp), dimension(2,2) :: data_dp
    type(NcDimension) :: z_dim
    type(NcVariable) :: z_var

    call fine%init(nx=4, ny=4, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    allocate(fine%lat(4,4), fine%lon(4,4))
    do j = 1, 4
      do i = 1, 4
        fine%lat(i,j) = real(j-1, dp)
        fine%lon(i,j) = real(i-1, dp)
      end do
    end do

    call coarse%init(nx=2, ny=2, cellsize=2.0_dp, coordsys=cartesian, y_direction=bottom_up)
    call coarse%upscale_aux_coords(fine)
    call test%assert_true(coarse%has_aux_coords(), 'coarse gained aux coords')

    call coarse%to_restart(nc_path, mask=.true., area=.true.)
    call restart_grid%from_restart(nc_path)
    call test%assert_true(restart_grid%is_matching(coarse, aux=.true.), 'restart grid matches original structure and aux data')
    call test%assert_close(restart_grid%cell_area, coarse%cell_area, 1.0e-4_dp, 'restart grid area matches original')

    nc = NcDataset(nc_path, "r")
    var = nc%getVariable("mask")
    call var%getData(mask_out)
    call test%assert_equal(shape(mask_out, kind=i4), [2,2])
    var = nc%getVariable("area")
    call var%getData(area_out)
    call test%assert_close(area_out(1,1), coarse%cell_area(1), 1.0e-4_dp)

    call nc%close()

    nc = NcDataset("tmp_z.nc", "w")
    z_dim = nc%setDimension("z", 1_i4)
    z_var = nc%setVariable("z", "f64", [z_dim])
    call z_var%setAttribute("axis", "Z")
    call test%assert_true(is_z_axis(z_var))
    call nc%close()

    data_dp = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2,2])
    call write_ascii_grid(path=ascii_path, ncols=2, nrows=2, xllcorner=0.0_dp, yllcorner=0.0_dp, &
      cellsize=1.0_dp, nodata=nodata_dp, data=transpose(data_dp), y_direction=bottom_up, is_xy=.false.)
  end subroutine test_upscale_and_file_io

  !> \brief Check periodic and cover checks.
  subroutine test_periodic_and_cover_checks(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: cart, sph, coarse, fine

    call cart%init(nx=10, ny=1, cellsize=1.0_dp, coordsys=cartesian)
    call sph%init(nx=360, ny=1, cellsize=1.0_dp, coordsys=spherical)
    call test%assert_false(cart%is_periodic())
    call test%assert_true(sph%is_periodic())

    call coarse%init(nx=2, ny=2, cellsize=2.0_dp, coordsys=cartesian, y_direction=bottom_up)
    call fine%init(nx=4, ny=4, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    call coarse%check_is_covering(fine)
    call fine%check_is_filling(coarse)

    coarse = fine%derive_coarse_grid(target_resolution=2.0_dp)
    fine = coarse%derive_fine_grid(target_resolution=1.0_dp)
    call test%assert_close(coarse%cellsize, 2.0_dp, 1.0e-4_dp)
    call test%assert_close(fine%cellsize, 1.0_dp, 1.0e-4_dp)
  end subroutine test_periodic_and_cover_checks

  !> \brief Round-trip grid data through an ASCII file.
  subroutine test_ascii_roundtrip(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    real(dp) :: d_in(2,2), d_ref(2,2)
    real(dp), allocatable :: d_out_dp(:,:)
    integer(i4) :: i_in(2,2)
    integer(i4), allocatable :: i_out(:,:)
    character(len=*), parameter :: path_dp = "tmp_ascii_dp.asc", path_i4 = "tmp_ascii_i4.asc"

    call grid%init(nx=2, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)
    d_in = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2,2])
    i_in = reshape([5_i4, 6_i4, 7_i4, 8_i4], [2,2])

    call write_ascii_grid(path_dp, ncols=2, nrows=2, xllcorner=0.0_dp, yllcorner=0.0_dp, &
      cellsize=1.0_dp, nodata=nodata_dp, data=d_in, y_direction=bottom_up)
    call read_ascii_grid(path_dp, d_out_dp, y_direction=bottom_up)
    d_ref = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2,2])
    call test%assert_close(d_out_dp, d_ref, 1.0e-4_dp)

    call write_ascii_grid(path_i4, ncols=2, nrows=2, xllcorner=0.0_dp, yllcorner=0.0_dp, &
      cellsize=1.0_dp, nodata=nodata_i4, data=i_in, y_direction=bottom_up)
    call read_ascii_grid(path_i4, i_out, y_direction=bottom_up)
    call test%assert_equal(i_out, i_in)
  end subroutine test_ascii_roundtrip

  !> \brief Check NetCDF reads of auxiliary coordinates and data.
  subroutine test_netcdf_helpers(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid
    type(NcDataset) :: nc
    type(NcVariable) :: var
    type(NcDimension) :: x_dim, y_dim
    type(data_t) :: data
    real(dp), allocatable :: lon(:,:), lat(:,:), vals(:,:)
    character(len=*), parameter :: path = "tmp_aux.nc"

    call grid%init(nx=2, ny=2, cellsize=1.0_dp, coordsys=cartesian, y_direction=bottom_up)

    nc = NcDataset(path, "w")
    x_dim = nc%setDimension("x", 2_i4)
    y_dim = nc%setDimension("y", 2_i4)
    lon = reshape([0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp], [2,2])
    lat = reshape([0.0_dp, 0.0_dp, 1.0_dp, 1.0_dp], [2,2])
    vals = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2,2])
    var = nc%setVariable("lon", "f64", [x_dim, y_dim])
    call var%setAttribute("standard_name", "longitude")
    call var%setAttribute("units", "degrees_east")
    call var%setData(lon)
    var = nc%setVariable("lat", "f64", [x_dim, y_dim])
    call var%setAttribute("standard_name", "latitude")
    call var%setAttribute("units", "degrees_north")
    call var%setData(lat)
    var = nc%setVariable("aux", "f64", [x_dim, y_dim])
    call var%setFillValue(-9999.0_dp)
    call var%setData(vals)
    call nc%close()

    call grid%aux_from_netcdf(path, lat="lat", lon="lon")
    call test%assert_true(grid%has_aux_coords())
    if (grid%has_aux_coords()) then
      call test%assert_close(grid%lat(2,2), 1.0_dp, 1.0e-4_dp)
    end if

    data%dtype = "f64"
    nc = NcDataset(path, "r")
    var = nc%getVariable("aux")
    call data_from_var(var, data, flip_y=.false.)
    call test%assert_close(data%data_dp(1,1), 1.0_dp, 1.0e-4_dp)
    call nc%close()
  end subroutine test_netcdf_helpers

  !> \brief Check that destroying a grid clears its owned storage.
  subroutine test_grid_destroy(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t) :: grid

    call grid%destroy()
    call grid%destroy()
    call test%assert_equal(grid%ncells, 0_i8)

    call grid%init(nx=2_i4, ny=2_i4, cellsize=1.0_dp, coordsys=cartesian)
    allocate(grid%lat(2, 2), grid%lon(2, 2))
    allocate(grid%lat_vertices(3, 3), grid%lon_vertices(3, 3))
    call grid%init(nx=1_i4, ny=1_i4, cellsize=2.0_dp, coordsys=cartesian)
    call test%assert_false(allocated(grid%lat))
    call test%assert_false(allocated(grid%lon))
    call test%assert_false(allocated(grid%lat_vertices))
    call test%assert_false(allocated(grid%lon_vertices))
    call test%assert_equal(grid%ncells, 1_i8)

    call grid%destroy()
    call grid%destroy()
    call test%assert_equal(grid%nx, 0_i4)
    call test%assert_equal(grid%ny, 0_i4)
    call test%assert_equal(grid%ncells, 0_i8)
    call test%assert_equal(grid%coordsys, cartesian)
    call test%assert_equal(grid%y_direction, top_down)
    call test%assert_close(grid%cellsize, 0.0_dp, 0.0_dp)
    call test%assert_false(allocated(grid%cell_area))
    call test%assert_false(allocated(grid%cell_ij))
    call test%assert_false(allocated(grid%mask))
    call test%assert_false(allocated(grid%mask_col_cnt))
    call test%assert_false(allocated(grid%mask_cum_col_cnt))

    call grid%init(nx=2_i4, ny=1_i4, cellsize=1.0_dp)
    call test%assert_equal(grid%ncells, 2_i8)
  end subroutine test_grid_destroy

end program test_mo_grid
