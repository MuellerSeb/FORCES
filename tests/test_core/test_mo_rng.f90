program test_mo_rng

  use mo_unittest, only: test_case, test_suite
  use, intrinsic :: ieee_arithmetic, only : ieee_is_finite
  use mo_kind, only : i4, i8, dp
  use mo_rng, only : get_timeseed, rng_state_size, rng_t

  implicit none

  type(test_suite) :: suite
  call suite%run('default_and_zero_state', test_default_and_zero_state)
  call suite%run('stream_offsets', test_stream_offsets)
  call suite%run('get_timeseed', test_get_timeseed)
  call suite%run('seed_expansion_reference', test_seed_expansion_reference)
  call suite%run('uniform_reference_sequence', test_uniform_reference_sequence)
  call suite%run('uniform_checkpoint_continuation', test_uniform_checkpoint_continuation)
  call suite%run('gaussian_checkpoint_continuation', test_gaussian_checkpoint_continuation)
  call suite%run('ranges_and_seed_reproducibility', test_ranges_and_seed_reproducibility)
  call suite%finish()

contains

  !> \brief Check defaults and recovery from an invalid RNG state.
  subroutine test_default_and_zero_state(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: default_rng, restored, seeded
    integer(i8) :: invalid_state(rng_state_size)
    real(dp) :: default_value, restored_value, seeded_value

    invalid_state = 0_i8
    invalid_state(5) = 1_i8
    call restored%set_state(invalid_state)
    call seeded%initialize(1_i8)

    call default_rng%normal(default_value)
    call restored%normal(restored_value)
    call seeded%normal(seeded_value)
    call test%assert_true(ieee_is_finite(default_value))
    call test%assert_equal(default_value, seeded_value)
    call test%assert_equal(restored_value, seeded_value)

  end subroutine test_default_and_zero_state

  !> \brief Check the equivalence of offset and explicitly seeded streams.
  subroutine test_stream_offsets(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: base, offset, reference
    integer(i8) :: seed
    integer(i8) :: base_state(rng_state_size), offset_state(rng_state_size), reference_state(rng_state_size)

    seed = huge(1_i8)
    call base%initialize(seed)
    call offset%initialize(seed, stream_id = 1_i8)
    call reference%initialize(-seed - 1_i8)
    call base%get_state(base_state)
    call offset%get_state(offset_state)
    call reference%get_state(reference_state)
    call test%assert_true(any(base_state(1 : 4) /= offset_state(1 : 4)))
    call test%assert_equal(offset_state, reference_state)

  end subroutine test_stream_offsets

  !> \brief Check ranges and spacing for time-based seeds.
  subroutine test_get_timeseed(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4) :: seed_i4, seeds_i4(2)
    integer(i8) :: seed_i8, seeds_i8(2)

    call get_timeseed(seed_i4)
    call get_timeseed(seed_i8)
    call get_timeseed(seeds_i4)
    call get_timeseed(seeds_i8)
    call get_timeseed(seeds_i4(:0))
    call get_timeseed(seeds_i8(:0))
    call test%assert_true(seed_i4 >= 0_i4 .and. seed_i4 < 86400000_i4)
    call test%assert_greater(seed_i8, 0_i8)
    call test%assert_equal(seeds_i4(2) - seeds_i4(1), 1000_i4)
    call test%assert_equal(seeds_i8(2) - seeds_i8(1), 1000_i8)

  end subroutine test_get_timeseed

  !> \brief Compare seed expansion to its reference state.
  subroutine test_seed_expansion_reference(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: rng
    integer(i8) :: state(rng_state_size)
    integer(i8), parameter :: expected(4) = [ &
            -7995527694508729151_i8, -4689498862643123097_i8, &
             -534904783426661026_i8,  8196980753821780235_i8]

    call rng%initialize(1_i8)
    call rng%get_state(state)

    call test%assert_equal(state(1 : 4), expected, 'SplitMix64 seed expansion should match the reference')
    call test%assert_equal(state(5 : 6), [0_i8, 0_i8], 'Gaussian cache should start empty')

  end subroutine test_seed_expansion_reference

  !> \brief Compare uniform draws to the reference sequence.
  subroutine test_uniform_reference_sequence(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: rng
    integer(i8), parameter :: expected(8) = [ &
            6331357011769570_i8, 4687676335253193_i8, &
            5171084433360200_i8, 3524774692670676_i8, &
            6279624914060390_i8, 1293181942366132_i8, &
             639918417231522_i8, 3433404264150589_i8]
    integer(i4) :: i
    real(dp) :: value, expected_value

    call rng%initialize(1_i8)
    do i = 1_i4, size(expected)
      call rng%uniform(value)
      expected_value = real(expected(i), dp) / 9007199254740992.0_dp
      call test%assert_equal(value, expected_value, 'xoshiro256** uniform sequence should match the reference')
    end do

  end subroutine test_uniform_reference_sequence

  !> \brief Check continuation of a restored uniform stream.
  subroutine test_uniform_checkpoint_continuation(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: rng
    integer(i8) :: checkpoint(rng_state_size)
    real(dp) :: expected(5), actual
    integer(i4) :: i

    call rng%initialize(12345_i8)
    do i = 1_i4, 3_i4
      call rng%uniform(actual)
    end do
    call rng%get_state(checkpoint)
    do i = 1_i4, size(expected)
      call rng%uniform(expected(i))
    end do
    call rng%set_state(checkpoint)
    do i = 1_i4, size(expected)
      call rng%uniform(actual)
      call test%assert_equal(actual, expected(i), 'restored uniform stream should continue exactly')
    end do

  end subroutine test_uniform_checkpoint_continuation

  !> \brief Check continuation of a restored Gaussian cache.
  subroutine test_gaussian_checkpoint_continuation(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: rng
    integer(i8) :: state(rng_state_size), checkpoint(rng_state_size)
    real(dp) :: first, expected, actual

    call rng%initialize(98765_i8)
    call rng%normal(first)
    call rng%get_state(state)
    call test%assert_equal(state(5), 1_i8, 'first Gaussian draw should cache its paired value')
    call rng%get_state(checkpoint)
    call rng%normal(expected)
    call rng%get_state(state)
    call test%assert_equal(state(5), 0_i8, 'second Gaussian draw should consume the cache')
    call rng%set_state(checkpoint)
    call rng%normal(actual)
    call test%assert_equal(actual, expected, 'restored Gaussian cache should continue exactly')

  end subroutine test_gaussian_checkpoint_continuation

  !> \brief Check seed reproducibility and output ranges.
  subroutine test_ranges_and_seed_reproducibility(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(rng_t) :: rng_a, rng_b, rng_c
    integer(i8) :: state_a(rng_state_size), state_c(rng_state_size)
    integer(i4) :: i
    real(dp) :: a, b, c, normal_value
    logical :: normal_is_finite

    call rng_a%initialize(0_i8)
    call rng_b%initialize(0_i8)
    call rng_c%initialize(-1_i8)
    call rng_a%get_state(state_a)
    call rng_c%get_state(state_c)
    call test%assert_true(any(state_a(1 : 4) /= 0_i8), 'zero seed should produce a valid state')
    call test%assert_true(any(state_c(1 : 4) /= 0_i8), 'negative seed bits should produce a valid state')

    do i = 1_i4, 1000_i4
      call rng_a%uniform(a)
      call rng_b%uniform(b)
      call rng_c%uniform(c)
      call test%assert_equal(a, b, 'equal seeds should reproduce the same sequence')
      call test%assert_true(a >= 0.0_dp .and. a < 1.0_dp, 'uniform draw should lie in [0,1)')
    end do
    call test%assert_true(a /= c, 'different seeds should produce different streams')

    call rng_a%normal(normal_value)
    normal_is_finite = normal_value == normal_value .and. abs(normal_value) <= huge(normal_value)
    call test%assert_true(normal_is_finite, 'Gaussian draw should be finite')

  end subroutine test_ranges_and_seed_reproducibility

end program test_mo_rng
