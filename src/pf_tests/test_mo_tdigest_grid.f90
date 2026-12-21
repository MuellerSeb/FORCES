program test_mo_tdigest_grid
  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, dp
  use mo_grid, only: grid_t
  use mo_constants, only: nodata_dp
  use mo_tdigest_grid, only: tdigest_grid_t
  use ieee_arithmetic, only: ieee_is_nan, ieee_value, ieee_quiet_nan
  implicit none

  type(test_suite) :: suite
  call suite%run('field_queries', test_field_queries)
  call suite%run('quantile_mapping_time_batches', test_quantile_mapping_time_batches)
  call suite%run('scc_siblings', test_scc_siblings)
  call suite%finish()

contains

  !> \brief Check digest queries for packed and masked grid fields.
  subroutine test_field_queries(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(tdigest_grid_t) :: digests
    logical :: mask(4,2)
    real(dp) :: field(4,2), result(4,2), quantiles(4,2), output(7), packed(7), scratch(7), nan
    integer(i4), parameter :: ids(7) = [1_i4, 1_i4, 0_i4, 2_i4, 2_i4, 3_i4, 1_i4]

    nan = ieee_value(0.0_dp, ieee_quiet_nan)
    mask = .true.
    mask(2,1) = .false.
    call grid%init(nx=4_i4, ny=2_i4, cellsize=1.0_dp, mask=mask)
    call digests%init(grid, 3_i4, ids)
    field = reshape([0.0_dp, 999.0_dp, 2.0_dp, 123.0_dp, 4.0_dp, 8.0_dp, nan, 1.0_dp], [4,2])
    call digests%add_field(field, scratch, weight=2.0_dp)
    call digests%prepare_queries()

    field(3,2) = 5.0_dp
    field(4,2) = nan
    call grid%pack_into(field, packed)
    call digests%cdf_packed(packed, output)
    call digests%cdf_field(field, result, packed, scratch)
    call test%assert_close(output(:2), [1.0_dp/6.0_dp, 5.0_dp/6.0_dp], 1.0e-14_dp)
    call test%assert_close(output(4:5), [0.25_dp, 0.75_dp], 1.0e-14_dp)
    call test%assert_true(ieee_is_nan(output(3)))
    call test%assert_all(ieee_is_nan(output(6:7)))
    call test%assert_equal(result(2,1), nodata_dp)
    call test%assert_equal(result(1,1), output(1))
    call test%assert_equal(result(3,1), output(2))
    call test%assert_equal(result(1:2,2), output(4:5))
    call test%assert_true(ieee_is_nan(result(4,1)))
    call test%assert_all(ieee_is_nan(result(3:4,2)))

    field = reshape([0.0_dp, 999.0_dp, 1.0_dp, 2.0_dp, 0.0_dp, 1.0_dp, 0.5_dp, nan], [4,2])
    call grid%pack_into(field, packed)
    call digests%quantile_packed(packed, output)
    call digests%quantile_field(field, quantiles, packed, scratch)
    call test%assert_equal(output(:2), [0.0_dp, 2.0_dp])
    call test%assert_equal(output(4:5), [4.0_dp, 8.0_dp])
    call test%assert_true(ieee_is_nan(output(3)))
    call test%assert_all(ieee_is_nan(output(6:7)))
    call test%assert_equal(quantiles(2,1), nodata_dp)
    call test%assert_equal(quantiles(1,1), output(1))
    call test%assert_equal(quantiles(3,1), output(2))
    call test%assert_equal(quantiles(1:2,2), output(4:5))
    call test%assert_true(ieee_is_nan(quantiles(4,1)))
    call test%assert_all(ieee_is_nan(quantiles(3:4,2)))
  end subroutine test_field_queries

  !> \brief Check quantile mapping over time and grid cells.
  subroutine test_quantile_mapping_time_batches(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: ncell = 32_i4, ntime = 96_i4
    type(grid_t), target :: grid
    type(tdigest_grid_t) :: model, reference
    real(dp) :: samples(ntime,ncell), observed(ntime,ncell), ranks(ntime,ncell), corrected(ntime,ncell)
    real(dp) :: nan
    integer(i4) :: k, t
    character(48) :: comparison

    nan = ieee_value(0.0_dp, ieee_quiet_nan)
    call grid%init(nx=ncell, ny=1_i4, cellsize=1.0_dp)
    call model%init(grid, ncell)
    call reference%init(grid, ncell)
    do k = 1_i4, ncell
      do t = 1_i4, ntime
        samples(t,k) = real(mod(11_i4*t,ntime)-k,dp)
      end do
      observed(:,k) = 2.0_dp*samples(:,k) + real(k,dp)
    end do
    samples(13,2) = nan
    observed(13,2) = nan
    samples(:,ncell) = nan
    observed(:,ncell) = nan
    call model%update_packed(samples, 0.3_dp)
    call reference%update_packed(observed, 0.3_dp)
    call model%prepare_queries()
    call reference%prepare_queries()
    call model%cdf_packed(samples, ranks)
    call reference%quantile_packed(ranks, corrected)
    compare_cells: do k = 1_i4, ncell-1_i4
      do t = 1_i4, ntime
        if (k == 2_i4 .and. t == 13_i4) cycle
        write(comparison, '("cell ",i0,", time step ",i0)') k, t
        call test%assert_close(corrected(t,k), observed(t,k), 1.0e-11_dp, trim(comparison))
        if (test%failed()) exit compare_cells
      end do
    end do compare_cells
    call test%assert_true(ieee_is_nan(corrected(13,2)))
    call test%assert_all(ieee_is_nan(corrected(:,ncell)))
  end subroutine test_quantile_mapping_time_batches

  !> \brief Check merges with shared downstream destinations.
  subroutine test_scc_siblings(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(grid_t), target :: grid
    type(tdigest_grid_t) :: digests
    integer(i4), parameter :: map(8) = [1_i4, 2_i4, 3_i4, 4_i4, 5_i4, 6_i4, 7_i4, 4_i4]
    real(dp) :: ranks(8)

    call grid%init(nx=8_i4, ny=1_i4, cellsize=1.0_dp)
    call digests%init(grid, 7_i4, map)
    call digests%add_packed([0.0_dp, 0.0_dp, 1.0_dp, 4.0_dp, 5.0_dp, 6.0_dp, 0.0_dp, 7.0_dp], 0.5_dp)
    !$omp parallel sections default(none) shared(digests)
    !$omp section
    call digests%merge_ids(4_i4, 1_i4)
    call digests%merge_ids(4_i4, 2_i4)
    !$omp section
    call digests%merge_ids(5_i4, 3_i4)
    !$omp end parallel sections
    call digests%merge_ids(6_i4, 4_i4)
    call digests%merge_ids(6_i4, 5_i4)
    call digests%prepare_queries()
    call digests%cdf_packed([0.0_dp, 0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp, 0.0_dp, 0.0_dp, 0.0_dp], ranks)
    call test%assert_close(ranks, [0.5_dp, 0.5_dp, 0.5_dp, 0.25_dp, 0.25_dp, 1.0_dp/7.0_dp, 0.5_dp, 0.25_dp], 1.0e-14_dp)
  end subroutine test_scc_siblings

end program test_mo_tdigest_grid
