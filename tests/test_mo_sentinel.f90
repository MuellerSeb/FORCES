program test_mo_sentinel

  use mo_unittest, only: test_case, test_suite
  use mo_sentinel, only : get_sentinel, set_sentinel, check_sentinel
  use mo_kind, only : i1, i2, i4, i8, sp, dp, spc, dpc

  implicit none

  type(test_suite) :: suite
  call suite%run('sentinel', test_sentinel)
  call suite%finish()

contains

  !> \brief Check sentinel values across supported data types.
  subroutine test_sentinel(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer(i1) :: sent_i1(2)
    integer(i2) :: sent_i2
    integer(i4) :: sent_i4
    integer(i8) :: sent_i8
    real(sp) :: sent_sp
    real(dp) :: sent_dp
    complex(spc) :: sent_spc
    complex(dpc) :: sent_dpc
    character :: sent_char
    character(:), allocatable, dimension(:) :: sent_str

    allocate(character(1) :: sent_str(3))

    call set_sentinel(sent_i1)
    call set_sentinel(sent_i2)
    call set_sentinel(sent_i4)
    call set_sentinel(sent_i8)
    call set_sentinel(sent_sp)
    call set_sentinel(sent_dp)
    call set_sentinel(sent_spc)
    call set_sentinel(sent_dpc)
    call set_sentinel(sent_char)
    call set_sentinel(sent_str)

    call test%assert_all(check_sentinel(sent_i1), "check sentinel i1")
    call test%assert_true(check_sentinel(sent_i2), "check sentinel i2")
    call test%assert_true(check_sentinel(sent_i4), "check sentinel i4")
    call test%assert_true(check_sentinel(sent_i8), "check sentinel i8")
    call test%assert_true(check_sentinel(sent_sp), "check sentinel sp")
    call test%assert_true(check_sentinel(sent_dp), "check sentinel dp")
    call test%assert_true(check_sentinel(sent_spc), "check sentinel spc")
    call test%assert_true(check_sentinel(sent_dpc), "check sentinel dpc")
    call test%assert_true(check_sentinel(sent_char), "check sentinel char")
    call test%assert_all(check_sentinel(sent_str), "check sentinel str")

    call test%assert_all(check_sentinel(get_sentinel(sent_i1)), "check get sentinel i1")
    call test%assert_true(check_sentinel(get_sentinel(sent_i2)), "check get sentinel i2")
    call test%assert_true(check_sentinel(get_sentinel(sent_i4)), "check get sentinel i4")
    call test%assert_true(check_sentinel(get_sentinel(sent_i8)), "check get sentinel i8")
    call test%assert_true(check_sentinel(get_sentinel(sent_sp)), "check get sentinel sp")
    call test%assert_true(check_sentinel(get_sentinel(sent_dp)), "check get sentinel dp")
    call test%assert_true(check_sentinel(get_sentinel(sent_spc)), "check get sentinel spc")
    call test%assert_true(check_sentinel(get_sentinel(sent_dpc)), "check get sentinel dpc")
    call test%assert_true(check_sentinel(get_sentinel(sent_char)), "check get sentinel char")
    call test%assert_all(check_sentinel(get_sentinel(sent_str)), "check get sentinel str")

    deallocate(sent_str)
    allocate(character(2) :: sent_str(3))

    sent_i1 = 1_i1
    sent_i2 = 1_i2
    sent_i4 = 1_i4
    sent_i8 = 1_i8
    sent_sp = 1._sp
    sent_dp = 1._dp
    sent_spc = (1._sp, 1._sp)
    sent_dpc = (1._dp, 1._dp)
    sent_char = "A"
    sent_str =  "AB"

    call test%assert_none(check_sentinel(sent_i1), "check not sentinel i1")
    call test%assert_false(check_sentinel(sent_i2), "check not sentinel i2")
    call test%assert_false(check_sentinel(sent_i4), "check not sentinel i4")
    call test%assert_false(check_sentinel(sent_i8), "check not sentinel i8")
    call test%assert_false(check_sentinel(sent_sp), "check not sentinel sp")
    call test%assert_false(check_sentinel(sent_dp), "check not sentinel dp")
    call test%assert_false(check_sentinel(sent_spc), "check not sentinel spc")
    call test%assert_false(check_sentinel(sent_dpc), "check not sentinel dpc")
    call test%assert_false(check_sentinel(sent_char), "check not sentinel char")
    call test%assert_none(check_sentinel(sent_str), "check not sentinel str")

  end subroutine test_sentinel

end program test_mo_sentinel
