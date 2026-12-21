module test_mo_nml_cases
  
  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4
  use mo_nml, only: open_nml, close_nml, position_nml, nunitnml, POSITIONED, MISSING

  implicit none
  
  integer, parameter :: nnml = 100
  character(len=*), parameter :: nfile = './files/namelist.txt'
  integer(i4) :: stat

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call suite%run('nml', test_nml)
    call suite%run('position_nml_records', test_position_nml_records)
    call suite%finish()
  end subroutine run_tests

  !> \brief Open, locate, and close groups in a namelist file.
  subroutine test_nml(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
  
    call open_nml(nfile, nnml)
    call position_nml('name1', unit=nnml, first=.true., status=stat)
    call test%assert_equal(stat, 0)
    call position_nml('name2', unit=nnml, status=stat)
    !call position_nml('kkkk', unit=nnml)
    call test%assert_equal(stat, 0)
    call position_nml('name3', unit=nnml, first=.true., status=stat)
    call test%assert_equal(stat, POSITIONED)
    call close_nml()
    call test%assert_equal(nunitnml, -1)

  end subroutine test_nml

  !> \brief Check exact group names and positioning across records.
  subroutine test_position_nml_records(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit, value
    integer(i4) :: result
    namelist /mixed/ value

    open(newunit=unit, status='scratch', form='formatted')
    write(unit, '(a)') '! &mixed value=90 /', '&mixed_extra value=91 /', '&mixed2 value=92 /'
    write(unit, '(a)') repeat(' ', 512) // '&MiXeD value=11 / ! first group'
    write(unit, '(a)') repeat(' ', 510) // '&MIXED value=22 /'

    call position_nml('mIxEd', unit=unit, status=result)
    call test%assert_equal(result, POSITIONED)
    if (result /= POSITIONED) then
      close(unit)
      return
    end if
    read(unit, nml=mixed)
    call test%assert_equal(value, 11)

    call position_nml('mixed', unit=unit, status=result, first=.false.)
    call test%assert_equal(result, POSITIONED)
    if (result /= POSITIONED) then
      close(unit)
      return
    end if
    read(unit, nml=mixed)
    call test%assert_equal(value, 22)

    call position_nml('mixed', unit=unit, status=result, first=.false.)
    call test%assert_equal(result, MISSING)
    call position_nml('mixed', unit=unit, status=result, first=.true.)
    call test%assert_equal(result, POSITIONED)
    if (result /= POSITIONED) then
      close(unit)
      return
    end if
    read(unit, nml=mixed)
    call test%assert_equal(value, 11)
    close(unit)
  end subroutine test_position_nml_records
  
end module test_mo_nml_cases

program test_mo_nml
  use test_mo_nml_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_nml
