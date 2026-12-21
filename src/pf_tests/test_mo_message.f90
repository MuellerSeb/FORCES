program test_mo_message
  use mo_unittest, only: test_case, test_suite
  use mo_message, only: message, warn_message, error_message, def_log_scope, use_log, &
    show_msg, show_warn, show_err, unit_warn, unit_err
  use mo_logging, only: log_unit, log_unit_error, log_level, LOG_INFO, log_set_config
  use logging_test_support, only: save_message_config, restore_message_config, &
    initialize_logging_tests, finalize_logging_tests
  implicit none

  type(test_suite) :: suite
  call initialize_logging_tests()
  call setup()
  call suite%run('plain_scope_and_advancement', test_plain_scope_and_advancement)
  call teardown()
  call setup()
  call suite%run('concatenation_and_visibility', test_concatenation_and_visibility)
  call teardown()
  call setup()
  call suite%run('plain_warning_and_error_visibility', test_plain_warning_and_error_visibility)
  call teardown()
  call setup()
  call suite%run('long_plain_scope_and_absent_allocatables', test_long_plain_scope_and_absent_allocatables)
  call teardown()
  call setup()
  call suite%run('logging_routing_and_visibility', test_logging_routing_and_visibility)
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

  !> \brief Check scope prefixes and advancing writes.
  subroutine test_plain_scope_and_advancement(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    call message('A', uni=unit, advance='no')
    call message('B', uni=unit, advance='YES')
    def_log_scope = 'mhm'
    call message('default', uni=unit)
    call message('override', uni=unit, scope='forces')
    call message('root', uni=unit, scope='')
    call message('alias', uni=unit, scope='#')
    call message('', uni=unit, scope='forces')
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'AB')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[mhm] default')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces] override')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'root')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'alias')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces]')
    close(unit)
  end subroutine test_plain_scope_and_advancement

  !> \brief Check message fragments and visibility overrides.
  subroutine test_concatenation_and_visibility(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit, ios
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    show_msg = .false.
    call message('hidden', uni=unit)
    call message('1', '2', '3', '4', '5', '6', '7', '8', '9', 'a', 'b', 'c', 'd', 'e', 'f', 'g', uni=unit, show=.true.)
    call message(t02='two ', t04='four', uni=unit, show=.true.)
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '123456789abcdefg')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'two four')
    read(unit, '(a)', iostat=ios) line
    call test%assert_true(ios < 0)
    close(unit)
  end subroutine test_concatenation_and_visibility

  !> \brief Check plain warning and error visibility.
  subroutine test_plain_warning_and_error_visibility(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit, ios
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    unit_warn = unit
    unit_err = unit
    show_msg = .false.
    def_log_scope = 'mhm'
    call warn_message('warning')
    call error_message('error', raise=.false.)
    show_warn = .false.
    show_err = .false.
    call warn_message('hidden')
    call error_message('hidden', raise=.false.)
    call warn_message('override', show=.true., scope='#')
    call error_message('override', raise=.false., show=.true., scope='forces')
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[mhm] warning')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[mhm] error')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'override')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[forces] override')
    read(unit, '(a)', iostat=ios) line
    call test%assert_true(ios < 0)
    close(unit)
  end subroutine test_plain_warning_and_error_visibility

  !> \brief Check long scopes and absent optional strings.
  subroutine test_long_plain_scope_and_absent_allocatables(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit
    character(len=1024) :: line
    character(:), allocatable :: scope, absent
    open(newunit=unit, status='scratch', action='readwrite')
    scope = repeat('s', 400)
    call message('body', uni=unit, scope=scope)
    def_log_scope = '#'
    call message(t02='root', t04=absent, uni=unit, scope=absent)
    def_log_scope = 'temporary'
    deallocate(def_log_scope)
    call message('reset', uni=unit)
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), '[' // scope // '] body')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'root')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), 'reset')
    close(unit)
  end subroutine test_long_plain_scope_and_absent_allocatables

  !> \brief Check logged message routing and visibility.
  subroutine test_logging_routing_and_visibility(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    integer :: unit, ignored_unit, ios
    character(len=256) :: line
    open(newunit=unit, status='scratch', action='readwrite')
    open(newunit=ignored_unit, status='scratch', action='readwrite')
    use_log = .true.
    log_unit = unit
    log_unit_error = unit
    log_level = LOG_INFO
    def_log_scope = 'mhm'
    call message('info', uni=ignored_unit, advance='no', scope='forces')
    call warn_message('warning')
    call error_message('error', raise=.false.)
    call message('hidden', show=.false.)
    show_msg = .false.
    show_warn = .false.
    show_err = .false.
    call message('global info')
    call warn_message('global warning')
    call error_message('global error', raise=.false.)
    call warn_message('hidden', show=.false.)
    call error_message('hidden', raise=.false., show=.false.)
    call warn_message('override', show=.true., scope='#')
    call error_message('override', raise=.false., show=.true., scope='#')
    call log_set_config(log_scope_filter='other')
    call message('filtered', scope='forces', show=.true.)
    call error_message('filtered', raise=.false., scope='forces', show=.true.)
    log_level = 0
    call message('quiet', scope='other', show=.true.)
    rewind(unit)
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [forces][INFO] info')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [mhm][WARN] warning')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [mhm][ERROR] error')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [mhm][INFO] global info')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [mhm][WARN] global warning')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [mhm][ERROR] global error')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [WARN] override')
    read(unit, '(a)') line
    call test%assert_equal(trim(line), ' [ERROR] override')
    read(unit, '(a)', iostat=ios) line
    call test%assert_true(ios < 0)
    rewind(ignored_unit)
    read(ignored_unit, '(a)', iostat=ios) line
    call test%assert_true(ios < 0)
    close(unit)
    close(ignored_unit)
  end subroutine test_logging_routing_and_visibility
end program test_mo_message
