program test_mo_tdigest
  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, dp
  use mo_tdigest, only: tdigest_t
  use ieee_arithmetic, only: ieee_is_nan
  implicit none

  type(test_suite) :: suite
  call suite%run('empty_and_prepare', test_empty_and_prepare)
  call suite%run('fractional_merge_and_ties', test_fractional_merge_and_ties)
  call suite%run('update_with_sample_weights', test_update_with_sample_weights)
  call suite%run('shared_read_only_batches', test_shared_read_only_batches)
  call suite%run('against_empirical_ranks', test_against_empirical_ranks)
  call suite%run('large_real_weights_and_range', test_large_real_weights_and_range)
  call suite%run('flat_slopes', test_flat_slopes)
  call suite%run('reach_cascade', test_reach_cascade)
  call suite%finish()

contains

  !> \brief Check an empty digest and query preparation.
  subroutine test_empty_and_prepare(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(tdigest_t) :: digest

    call test%assert_equal(digest%size(), 0.0_dp)
    call test%assert_true(ieee_is_nan(digest%min()))
    call test%assert_true(ieee_is_nan(digest%max()))
    call test%assert_true(ieee_is_nan(digest%cdf(0.0_dp)))
    call test%assert_true(ieee_is_nan(digest%quantile(0.5_dp)))
    call digest%add(-2.0_dp, 0.5_dp)
    call test%assert_false(digest%queries_prepared())
    call digest%prepare_queries()
    call digest%prepare_queries()
    call test%assert_true(digest%queries_prepared())
    call test%assert_equal(digest%size(), 0.5_dp)
    call test%assert_equal(digest%min(), -2.0_dp)
    call test%assert_equal(digest%max(), -2.0_dp)
    call test%assert_equal(digest%cdf(-2.0_dp), 0.5_dp)
    call test%assert_equal(digest%quantile(0.5_dp), -2.0_dp)
    call digest%add(0.0_dp)
    call test%assert_false(digest%queries_prepared())
    call digest%init()
    call test%assert_equal(digest%size(), 0.0_dp)
  end subroutine test_empty_and_prepare

  !> \brief Check fractional sample weights, merging, and ties.
  subroutine test_fractional_merge_and_ties(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(tdigest_t) :: digest, source
    real(dp) :: before, after
    integer(i4) :: i

    do i = 1_i4, 40_i4
      call source%add(0.0_dp, 0.125_dp)
    end do
    call source%add(1.0_dp, 0.25_dp)
    call digest%add(0.0_dp, 0.5_dp)
    call digest%add(2.0_dp, 0.75_dp)
    call digest%merge(source)
    call test%assert_equal(source%size(), 5.25_dp)
    call test%assert_false(source%queries_prepared())
    call test%assert_equal(digest%size(), 6.5_dp)
    call digest%prepare_queries()
    call test%assert_close(digest%cdf(0.0_dp), 2.75_dp/6.5_dp, 1.0e-14_dp)
    call test%assert_close(digest%cdf(2.0_dp), 1.0_dp-0.375_dp/6.5_dp, 1.0e-14_dp)
    call test%assert_equal(digest%quantile(0.7_dp), 0.0_dp)
    call test%assert_equal(digest%quantile(0.9_dp), 2.0_dp)
    call source%prepare_queries()
    call test%assert_close(source%cdf(0.0_dp), 2.5_dp/5.25_dp, 1.0e-14_dp)

    call digest%init()
    call digest%update([-2.0_dp, 0.0_dp, 0.0_dp, 4.0_dp], 0.5_dp)
    call digest%prepare_queries()
    call test%assert_close(digest%cdf(0.0_dp), 0.5_dp, 1.0e-14_dp)
    call test%assert_equal(digest%quantile(0.25_dp), -2.0_dp)
    call test%assert_equal(digest%quantile(0.75_dp), 4.0_dp)
    before = -0.7_dp
    after = digest%quantile(digest%cdf(before))
    call test%assert_close(after, before, 1.0e-14_dp)
  end subroutine test_fractional_merge_and_ties

  !> \brief Check updating a digest with individual sample weights.
  subroutine test_update_with_sample_weights(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(tdigest_t) :: digest
    real(dp), parameter :: weights(6) = [0.5_dp, -1.0_dp, 2.25_dp, -1.0_dp, 1.25_dp, -1.0_dp]

    call digest%update(values=[0.0_dp, 1.0_dp, 2.0_dp], weights=weights(1::2))
    call test%assert_equal(digest%size(), 4.0_dp)
    call digest%prepare_queries()
    call test%assert_equal(digest%cdf(0.0_dp), 0.0625_dp)
    call test%assert_equal(digest%cdf(1.0_dp), 0.40625_dp)
    call test%assert_equal(digest%cdf(2.0_dp), 0.84375_dp)
    call test%assert_equal(digest%quantile(0.40625_dp), 1.0_dp)
  end subroutine test_update_with_sample_weights

  !> \brief Compare serial, parallel, and strided digest queries.
  subroutine test_shared_read_only_batches(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: chunks = 16_i4, block_length = 35_i4, n = chunks*block_length
    real(dp), parameter :: points(7) = [1.0_dp, 0.0_dp, 2.0_dp, -1.0_dp, 3.0_dp, 1.5_dp, 1.0_dp]
    type(tdigest_t) :: digest
    real(dp) :: queries(n), serial(n), parallel(n), strided(2*n), quantiles(n)
    integer(i4) :: i, chunk, first, last

    call digest%add(0.0_dp, 2.0_dp)
    call digest%add(1.0_dp, 4.0_dp)
    call digest%add(2.0_dp, 4.0_dp)
    call digest%prepare_queries()
    do i = 1_i4, n
      queries(i) = points(mod(i-1_i4,size(points))+1_i4)
    end do
    call digest%cdf_batch(queries, serial)
    !$omp parallel do default(none) shared(digest, queries, parallel) private(first,last) schedule(static)
    do chunk = 1_i4, chunks
      first = (chunk-1_i4)*block_length + 1_i4
      last = chunk*block_length
      call digest%cdf_batch(queries(first:last), parallel(first:last))
    end do
    !$omp end parallel do
    strided = -1.0_dp
    call digest%cdf_batch(queries, strided(1::2))
    call digest%quantile_batch(serial, quantiles)
    call test%assert_equal(parallel, serial, "parallel CDF")
    call test%assert_equal((strided(1::2)), serial, "strided CDF")
    call test%assert_equal((strided(2::2)), -1.0_dp, "untouched CDF output")
    do i = 1_i4, n
      call test%assert_equal(serial(i), digest%cdf(queries(i)))
      call test%assert_equal(quantiles(i), digest%quantile(serial(i)))
    end do
    call test%assert_close(serial(:5), [0.4_dp, 0.1_dp, 0.8_dp, 0.0_dp, 1.0_dp], 1.0e-14_dp)
    call test%assert_equal(digest%size(), 10.0_dp)
  end subroutine test_shared_read_only_batches

  !> \brief Compare digest estimates to empirical ranks.
  subroutine test_against_empirical_ranks(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: n = 4096_i4
    real(dp), parameter :: pi = acos(-1.0_dp)
    real(dp), parameter :: probabilities(7) = [0.001_dp, 0.01_dp, 0.1_dp, 0.5_dp, 0.9_dp, 0.99_dp, 0.999_dp]
    type(tdigest_t) :: digest
    real(dp) :: ordered(n), inputs(n), quantiles(7), q, rank, last_cdf, cdf
    integer(i4) :: fixture, i

    do fixture = 1_i4, 3_i4
      do i = 1_i4, n
        q = real(i,dp)/real(n+1_i4,dp)
        select case (fixture)
        case (1)
          ordered(i) = 10.0_dp*q-5.0_dp
        case (2)
          ordered(i) = q**5
        case (3)
          ordered(i) = tan(pi*(q-0.5_dp))
        end select
      end do
      do i = 1_i4, n
        inputs(i) = ordered(mod((i-1_i4)*37_i4,n)+1_i4)
      end do
      call digest%init()
      call digest%update(inputs, 0.3_dp)
      call digest%prepare_queries()
      call digest%quantile_batch(probabilities, quantiles)
      last_cdf = 0.0_dp
      do i = 1_i4, n, 17_i4
        cdf = digest%cdf(ordered(i))
        rank = (real(i,dp)-0.5_dp)/real(n,dp)
        call test%assert_greater_equal(cdf, last_cdf)
        call test%assert_close(cdf, rank, 0.015_dp)
        last_cdf = cdf
      end do
      do i = 1_i4, size(probabilities)
        rank = real(count(ordered <= quantiles(i)),dp)/real(n,dp)
        call test%assert_close(rank, probabilities(i), 0.015_dp)
      end do
    end do
  end subroutine test_against_empirical_ranks

  !> \brief Check queries with large sample values and weights.
  subroutine test_large_real_weights_and_range(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(tdigest_t) :: digest
    real(dp), parameter :: limit = huge(0.0_dp), weight = 2.0_dp**54

    call digest%update([-limit, 0.0_dp, limit], weight)
    call digest%prepare_queries()
    call test%assert_equal(digest%size(), 3.0_dp*weight)
    call test%assert_close(digest%cdf(-limit), 1.0_dp/6.0_dp, 1.0e-14_dp)
    call test%assert_close(digest%cdf(0.0_dp), 0.5_dp, 1.0e-14_dp)
    call test%assert_equal(digest%quantile(0.25_dp), -limit)
    call test%assert_equal(digest%quantile(0.75_dp), limit)
  end subroutine test_large_real_weights_and_range

  !> \brief Check ranks and quantiles for repeated values.
  subroutine test_flat_slopes(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(tdigest_t) :: digest
    integer(i4) :: i

    do i = 1_i4, 1000000_i4
      call digest%add(merge(0.0_dp, 1.0_dp, mod(i-1_i4,5_i4) < 2_i4))
    end do
    call digest%prepare_queries()
    call test%assert_close(digest%cdf(0.0_dp), 0.2_dp, 1.0e-14_dp)
    call test%assert_close(digest%cdf(0.5_dp), 0.4_dp, 1.0e-14_dp)
    call test%assert_close(digest%cdf(1.0_dp), 0.7_dp, 1.0e-14_dp)
    call test%assert_equal(digest%quantile(0.3_dp), 0.0_dp)
    call test%assert_equal(digest%quantile(0.41_dp), 1.0_dp)
  end subroutine test_flat_slopes

  !> \brief Check cascading merges across reaches.
  subroutine test_reach_cascade(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i4), parameter :: reaches = 250_i4
    type(tdigest_t) :: digests(reaches)
    integer(i4) :: id, sample
    real(dp) :: flat(reaches), upstream(reaches), weight, slope

    flat = 0.0_dp
    upstream = 0.0_dp
    do id = 1_i4, reaches
      do sample = 1_i4, 40_i4
        weight = real(1_i4+mod(sample+id,3_i4),dp)*0.25_dp
        slope = 0.0_dp
        if (mod(7_i4*id+11_i4*sample,25_i4) >= 10_i4) slope = real(1_i4+mod(sample*id,97_i4),dp)
        if (slope == 0.0_dp) flat(id) = flat(id) + weight
        upstream(id) = upstream(id) + weight
        call digests(id)%add(slope, weight)
      end do
    end do
    do id = 2_i4, reaches
      call digests(id)%merge(digests(id-1_i4))
      flat(id) = flat(id) + flat(id-1_i4)
      upstream(id) = upstream(id) + upstream(id-1_i4)
    end do
    do id = 1_i4, reaches
      call digests(id)%prepare_queries()
      call test%assert_equal(digests(id)%size(), upstream(id))
      call test%assert_close(digests(id)%cdf(0.0_dp), 0.5_dp*flat(id)/upstream(id), 1.0e-14_dp)
    end do
  end subroutine test_reach_cascade
end program test_mo_tdigest
