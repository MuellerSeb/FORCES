program test_mo_glob
  use mo_unittest, only: test_case, test_suite
  use mo_glob, only: glob_match

  implicit none

  type(test_suite) :: suite
  call suite%run('glob', test_glob)
  call suite%finish()

contains

  !> \brief Check wildcard matching.
  subroutine test_glob(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    call test%assert_true(glob_match('dag', 'dag'))
    call test%assert_false(glob_match('dag', 'dagger'))
    call test%assert_true(glob_match('dag*', 'dagger'))
    call test%assert_true(glob_match('*dag', 'rockdag'))
    call test%assert_true(glob_match('*dag*', 'rockdagger'))
    call test%assert_true(glob_match('d?g', 'dig'))
    call test%assert_true(glob_match('*d?g*', 'rockdigger'))
    call test%assert_false(glob_match('d?g', 'ding'))
    call test%assert_true(glob_match('d*?g', 'doing'))
    call test%assert_false(glob_match('d*?g', 'dg'))
  end subroutine test_glob

end program test_mo_glob
