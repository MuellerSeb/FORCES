program test_mo_timer
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind,  only: i4, dp, sp
  use mo_timer, only: max_timers, timers_init, timer_clear, timer_start, timer_stop, timer_get
  
  implicit none

  type(test_suite) :: suite
  call suite%run('timer', test_timer)
  call suite%finish()

contains

  !> \brief Check timer initialization, accumulation, and reset.
  subroutine test_timer(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    integer(i4) :: i
    ! Keep the timed workload observable in optimized builds.
    real(dp), allocatable, volatile :: r(:)
    real(sp) :: timer1, timer2

    ! Initialise timers
    call timers_init
    do i=1, max_timers
      call timer_clear(i)
      call test%assert_equal(timer_get(i), 0.0_sp, 'Sanity test: Timer reset to 0')
    end do
    !
    ! Do something
    allocate(r(1000000))
    call timer_start(1)
    ! r = huge(1.0_dp)
    r = 1.0_dp/epsilon(1.0_dp)
    do i=1, 10
      r = r**(1.0_dp/real(i,dp))
    end do
    call timer_stop(1)
    timer1 = timer_get(1)
    call test%assert_greater(timer1, 0.0_sp, 'Sanity test: Timer start after computation')
    !
    ! Do it again
    call timer_start(1)
    ! r = huge(1.0_dp)
    r = 1.0_dp/epsilon(1.0_dp)
    do i=1, 10
      r = r**(1.0_dp/real(i,dp))
    end do
    call timer_stop(1)
    timer2 = timer_get(1)
    call test%assert_greater(timer2, timer1, 'Sanity test: Timer comparison after additional computation')
    !
    ! Reset timer
    call timer_clear(1)
    call test%assert_equal(timer_get(1), 0.0_sp)
    
  end subroutine test_timer
  
end program test_mo_timer
