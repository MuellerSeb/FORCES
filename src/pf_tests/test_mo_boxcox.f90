program test_mo_boxcox

  use mo_unittest, only: test_case, test_suite
  use mo_kind,    only: dp, sp
  use mo_boxcox,  only: boxcox, invboxcox

  implicit none

  logical, dimension(20) :: masking = [ &
    .true., .true., .false., .true., .false., &
    .true., .false., .false., .true., .false., &
    .true., .true., .false., .true., .false., &
    .true., .false., .false., .true., .false.]

  type(test_suite) :: suite
  call suite%run('boxcox_dp', test_boxcox_dp)
  call suite%run('boxcox_sp', test_boxcox_sp)
  call suite%finish()

contains

  !> \brief Check double-precision Box-Cox round trips.
  subroutine test_boxcox_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(20) :: dx  = [ &
      4.86, 4.92, 3.37, 3.29, 4.43, 1.53, 3.76, 0.35, &
      1.73, 1.98, 4.26, 4.64, 2.88, 2.35, 8.35, 5.6 , &
      4.28,13.04, 8.94, 3.94 ]
    real(dp), dimension(20) :: dy, dyx
    real(dp)                :: dl = 2.5_dp
    real(dp)                :: t = 1000._dp * epsilon(1.0_dp)

    dy  = boxcox(dx, dl)
    dyx = invboxcox(dy, dl)

    call test%assert_close(dyx, dx, t, 'boxcox double precision')

    dy  = boxcox(dx, dl, mask= masking)
    dyx = invboxcox(dy, dl, mask= masking)

    call test%assert_close(dyx, dx, t, 'boxcox double precision masked')
    call test%assert_close(invboxcox(dy(1), dl), dx(1), t, 'boxcox 0d double precision masked')

    dl = 0.5_dp*tiny(0.0_dp)
    dy  = boxcox(dx, dl, mask= masking)
    dyx = invboxcox(dy, dl, mask= masking)

    call test%assert_close(dyx, dx, t, 'boxcox double precision masked small lambda')
    call test%assert_close(invboxcox(dy(1), dl), dx(1), t, 'boxcox 0d double precision small lambda')

  end subroutine test_boxcox_dp

  !> \brief Check single-precision Box-Cox round trips.
  subroutine test_boxcox_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(sp), dimension(20) :: dx  = [ &
      4.86, 4.92, 3.37, 3.29, 4.43, 1.53, 3.76, 0.35, &
      1.73, 1.98, 4.26, 4.64, 2.88, 2.35, 8.35, 5.6 , &
      4.28,13.04, 8.94, 3.94 ]
    real(sp), dimension(20) :: dy, dyx
    real(sp)                :: dl = 2.5_sp
    real(sp)                :: t = 1000._sp * epsilon(1.0_sp)

    dy  = boxcox(dx, dl)
    dyx = invboxcox(dy, dl)

    call test%assert_close(dyx, dx, t, 'boxcox single precision')

    dy  = boxcox(dx, dl, mask= masking)
    dyx = invboxcox(dy, dl, mask= masking)

    call test%assert_close(dyx, dx, t, 'boxcox single precision masked')
    call test%assert_close(invboxcox(dy(1), dl), dx(1), t, 'boxcox 0d single precision masked')

    dl = 0.5_sp*tiny(0.0_sp)
    dy  = boxcox(dx, dl, mask= masking)
    dyx = invboxcox(dy, dl, mask= masking)

    call test%assert_close(dyx, dx, t, 'boxcox single precision masked small lambda')
    call test%assert_close(invboxcox(dy(1), dl), dx(1), t, 'boxcox 0d single precision small lambda')

  end subroutine test_boxcox_sp

end program test_mo_boxcox
