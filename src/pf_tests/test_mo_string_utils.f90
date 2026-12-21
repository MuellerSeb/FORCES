program test_mo_string_utils

  use mo_unittest, only: test_case, test_suite
  USE mo_kind,   ONLY: i4, i8, dp, sp
  USE mo_string_utils, ONLY: tolower, toupper, separator, num2str, nonull, compress
  USE mo_string_utils, ONLY: startswith, equalStrings, splitString
  USE mo_string_utils, ONLY: DIVIDE_STRING

  implicit none

  character(len=100)                        :: sout, sundef
  character(256), dimension(:), allocatable :: strArr

  type(test_suite) :: suite
  call suite%run('string_utils', test_string_utils)
  call suite%finish()

contains

  !> \brief Check string conversion, formatting, and splitting.
  subroutine test_string_utils(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    Write(*,*) ''
    Write(*,*) 'Test mo_string_utils.f90'

    ! tolower
    sout = tolower('Hallo ')
    call test%assert_equal(sout, 'hallo')
    ! toupper
    sout = toupper('Hallo')
    call test%assert_equal(sout, 'HALLO')
    ! num2str
    sout = separator
    call test%assert_equal(sout(1:3), '---')
    sout = num2str(3.141592653589793238462643383279502884197_dp, '(F5.3)')
    call test%assert_equal(sout, '3.142')
    sout = num2str(3.141592653589793238462643383279502884197_sp, '(F5.3)')
    call test%assert_equal(sout, '3.142')
    sout = num2str(101_i4, '(I3)')
    call test%assert_equal(sout, '101')
    sout = num2str(101_i8, '(I3)')
    call test%assert_equal(sout, '101')
    sout = num2str(.true., '(L1)')
    call test%assert_equal(sout, 'T')
    ! nonull
    call test%assert_true(nonull(sout))
    sundef = achar(0)
    call test%assert_false(nonull(sundef))
    ! compress
    sout = compress('H a      l l o       ')
    call test%assert_equal(sout, 'Hallo')
    ! startswith
    call test%assert_true(startswith("Thisisatest","T") .and. startswith("Thisisatest","This"))
    call test%assert_false(startswith("Thisisatest","t") .or. startswith("Thisisatest","test_*"))
    ! equalStrings
    call test%assert_true(equalStrings("Thisis","Thisis") .and. equalStrings("test*_<","test*_<"))
    call test%assert_false(equalStrings("Thisis","THISIS") .or. equalStrings("test*_<","est*_<"))
    ! splitString
    strArr = splitString('I want to test this routine!', ' ')
    call test%assert_equal(strArr(1), 'I')
    call test%assert_equal(strArr(2), 'want')
    call test%assert_equal(strArr(3), 'to')
    call test%assert_equal(strArr(4), 'test')
    call test%assert_equal(strArr(5), 'this')
    call test%assert_equal(strArr(6), 'routine!')
    strArr = splitString('I,want,to,test,this,routine!', ',')
    call test%assert_equal(strArr(1), 'I')
    call test%assert_equal(strArr(2), 'want')
    call test%assert_equal(strArr(3), 'to')
    call test%assert_equal(strArr(4), 'test')
    call test%assert_equal(strArr(5), 'this')
    call test%assert_equal(strArr(6), 'routine!')
    strArr = splitString('w!hat_s-a+bout=-sp.eci,al-chara<cte>rs?', '-')
    call test%assert_equal(strArr(1), 'w!hat_s')
    call test%assert_equal(strArr(2), 'a+bout=')
    call test%assert_equal(strArr(3), 'sp.eci,al')
    call test%assert_equal(strArr(4), 'chara<cte>rs?')
    strArr = splitString('multi_+character_*splits_+should work_+', '_+')
    call test%assert_equal(strArr(1), 'multi')
    call test%assert_equal(strArr(2), 'character_*splits')
    call test%assert_equal(strArr(3), 'should work')
    call test%assert_equal(strArr(4), '')

    call DIVIDE_STRING('I want to test this routine!', ' ', strArr)
    call test%assert_equal(strArr(1), 'I')
    call test%assert_equal(strArr(2), 'want')
    call test%assert_equal(strArr(3), 'to')
    call test%assert_equal(strArr(4), 'test')
    call test%assert_equal(strArr(5), 'this')
    call test%assert_equal(strArr(6), 'routine!')
    call DIVIDE_STRING('I,want,to,test,this,routine!', ',', strArr)
    call test%assert_equal(strArr(1), 'I')
    call test%assert_equal(strArr(2), 'want')
    call test%assert_equal(strArr(3), 'to')
    call test%assert_equal(strArr(4), 'test')
    call test%assert_equal(strArr(5), 'this')
    call test%assert_equal(strArr(6), 'routine!')
    call DIVIDE_STRING("w!hat_s-a+bout=-sp.eci,al-chara<cte>rs?", '-', strArr)
    call test%assert_equal(strArr(1), 'w!hat_s')
    call test%assert_equal(strArr(2), 'a+bout=')
    call test%assert_equal(strArr(3), 'sp.eci,al')
    call test%assert_equal(strArr(4), 'chara<cte>rs?')

  end subroutine test_string_utils

end program test_mo_string_utils
