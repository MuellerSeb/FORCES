program test_mo_forces_message
  use mo_unittest, only: test_case, test_suite
  use mo_forces_message, only: message, warn_message, error_message
  use mo_message, only: def_log_scope, use_log, show_warn, unit_msg, unit_warn, unit_err
  use mo_logging, only: log_unit, log_unit_error, log_level, LOG_INFO
  use logging_test_support, only: save_message_config, restore_message_config, &
    initialize_logging_tests, finalize_logging_tests
  implicit none

  type(test_suite) :: suite
  call initialize_logging_tests()
  call setup()
  call suite%run('library_default_and_optional_forwarding', test_library_default_and_optional_forwarding)
  call teardown()
  call setup()
  call suite%run('library_logged_scope', test_library_logged_scope)
  call teardown()
  call finalize_logging_tests()
  call suite%finish()

contains
  !> \brief Save message settings before a test case.
  subroutine setup()
    call save_message_config()
  end subroutine setup

  !> \brief Restore message settings after a test case.
  subroutine teardown()
    call restore_message_config()
  end subroutine teardown

  !> \brief Check the library scope and optional message arguments.
  subroutine test_library_default_and_optional_forwarding(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit, ios
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    unit_msg = unit
    unit_warn = unit
    unit_err = unit
    def_log_scope = 'mhm'
    call message('default')
    call message('root', scope='#')
    call message(t02='two ', t04='four', scope='explicit')
    call warn_message('warning')
    call error_message('error', raise=.false.)
    show_warn = .false.
    call warn_message('hidden')
    call warn_message('override', uni=unit, scope='', show=.true.)
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces] default')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'root')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[explicit] two four')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces] warning')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces] error')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'override')
    read(unit, '(a)', iostat=ios) line
    call test%assert_true(ios < 0)
    call test%assert_true(allocated(def_log_scope), 'Default message scope is still allocated')
    if (allocated(def_log_scope)) call test%assert_equal(def_log_scope, 'mhm')
    close(unit)
  end subroutine test_library_default_and_optional_forwarding

  !> \brief Check the library scope in log output.
  subroutine test_library_logged_scope(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    use_log = .true.
    log_unit = unit
    log_unit_error = unit
    log_level = LOG_INFO
    def_log_scope = 'mhm'
    call message('default')
    call warn_message('override', scope='custom')
    call error_message('root', raise=.false., scope='')
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [forces][INFO] default')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [custom][WARN] override')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [ERROR] root')
    close(unit)
  end subroutine test_library_logged_scope
end program test_mo_forces_message
