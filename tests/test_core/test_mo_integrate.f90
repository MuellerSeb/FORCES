program test_mo_integrate

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, sp, dp
  use mo_integrate, only: int_regular

  implicit none

  integer(i4), parameter :: n=9

  type(test_suite) :: suite
  call suite%run('integrate_dp', test_integrate_dp)
  call suite%run('integrate_sp', test_integrate_sp)
  call suite%finish()

contains

  !> \brief Integrate regularly spaced double-precision data.
  subroutine test_integrate_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(n)  ::  dat
    real(dp)                ::  t=1.0E-5_dp
    integer(i4)             ::  i

    forall(i=1:n) dat(i) = real(i, dp)

    call test%assert_close(int_regular(dat), 40.0_dp, t, 'int_regular double precision')

  end subroutine test_integrate_dp

  !> \brief Integrate regularly spaced single-precision data.
  subroutine test_integrate_sp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(sp), dimension(n)  ::  dat
    real(sp)                ::  t=1.0E-5_sp
    integer(i4)             ::  i

    forall(i=1:n) dat(i) = real(i, sp)

    call test%assert_close(int_regular(dat), 40.0_sp, t, 'int_regular single precision')

  end subroutine test_integrate_sp

end program test_mo_integrate
