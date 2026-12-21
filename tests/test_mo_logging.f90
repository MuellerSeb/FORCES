program test_mo_logging
  use mo_unittest, only: test_case, test_suite
  use mo_logging, only: logp, logl, log_set_config, log_level, logu, log_unit, log_unit_error, &
    LOG_INFO, LOG_FATAL, LOG_ERROR, LOG_WARN, LOG_DEBUG
  use logging_test_support, only: save_message_config, restore_message_config, &
    initialize_logging_tests, finalize_logging_tests
  implicit none

  type(test_suite) :: suite
  call initialize_logging_tests()
  call setup()
  call suite%run('scope_filters_and_fatal_visibility', test_scope_filters_and_fatal_visibility)
  call teardown()
  call setup()
  call suite%run('leaders_and_long_scopes', test_leaders_and_long_scopes)
  call teardown()
  call setup()
  call suite%run('source_metadata_and_severity_units', test_source_metadata_and_severity_units)
  call teardown()
  call finalize_logging_tests()
  call suite%finish()

contains
  !> \brief Save message settings before a test case.
  subroutine setup()
    call save_message_config()
    log_level = LOG_INFO
  end subroutine setup

  !> \brief Restore message settings after a test case.
  subroutine teardown()
    call restore_message_config()
  end subroutine teardown

  !> \brief Check scope filtering and fatal message visibility.
  subroutine test_scope_filters_and_fatal_visibility(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    call test%assert_true(logp(LOG_INFO, scope='forces'))
    call test%assert_true(logp(LOG_INFO))
    call test%assert_true(logp(LOG_FATAL, only_n=0, scope='forces'))
    call log_set_config(log_scope_filter='#')
    call test%assert_true(logp(LOG_INFO))
    call test%assert_true(logp(LOG_INFO, scope='#'))
    call test%assert_false(logp(LOG_INFO, scope='forces'))
    call test%assert_true(logp(LOG_FATAL, scope='forces'))
    call log_set_config(log_scope_filter='#,FORCES*,grid?')
    call test%assert_true(logp(LOG_INFO))
    call test%assert_true(logp(LOG_INFO, scope='forces'))
    call test%assert_true(logp(LOG_INFO, scope='Forces_grid'))
    call test%assert_true(logp(LOG_INFO, scope='grid1'))
    call test%assert_false(logp(LOG_INFO, scope='other'))
    call test%assert_false(logp(LOG_DEBUG, scope='forces'))
    call log_set_config(log_scope_filter='*')
    call test%assert_true(logp(LOG_INFO, scope='other'))
    call log_set_config(log_scope_filter='')
    call test%assert_true(logp(LOG_INFO, scope='other'))
    call log_set_config(log_scope_filter='other')
    call test%assert_false(logp(LOG_INFO))
    call test%assert_true(logp(LOG_FATAL, scope='forces'))
    log_level = 0
    call test%assert_false(logp(LOG_FATAL, scope='forces'))
  end subroutine test_scope_filters_and_fatal_visibility

  !> \brief Check log prefixes and long scope names.
  subroutine test_leaders_and_long_scopes(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(:), allocatable :: leader, scope
    leader = logl(LOG_INFO)
    call test%assert_equal(leader, '[INFO] ')
    leader = logl(LOG_INFO, scope='#')
    call test%assert_equal(leader, '[INFO] ')
    leader = logl(LOG_WARN, scope='forces')
    call test%assert_equal(leader, '[forces][WARN] ')
    leader = logl(LOG_INFO, plain=.true., scope='forces')
    call test%assert_equal(leader, '[forces] ')
    leader = logl(LOG_INFO, plain=.true.)
    call test%assert_equal(leader, '')
    scope = repeat('x', 400)
    leader = logl(LOG_INFO, scope=scope)
    call test%assert_equal(leader, '[' // scope // '][INFO] ')
    leader = logl(LOG_DEBUG)
    call test%assert_true(allocated(leader), 'Filtered log prefix is allocated')
    if (allocated(leader)) call test%assert_equal(leader, '')
    leader = logl(99)
    call test%assert_equal(leader, '')
    log_level = 0
    leader = logl(LOG_FATAL, scope='forces')
    call test%assert_equal(leader, '')
  end subroutine test_leaders_and_long_scopes

  !> \brief Check source metadata and output routing.
  subroutine test_source_metadata_and_severity_units(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    character(:), allocatable :: leader
    call log_set_config(log_output_line=.true.)
    leader = logl(LOG_INFO, file='/path/source.F90', line=12, scope='forces')
    call test%assert_equal(leader, 'source.F90:12 [forces][INFO] ')
    call test%assert_equal(logu(LOG_INFO), log_unit)
    call test%assert_equal(logu(LOG_WARN), log_unit)
    call test%assert_equal(logu(LOG_ERROR), log_unit_error)
    call test%assert_equal(logu(LOG_FATAL), log_unit_error)
  end subroutine test_source_metadata_and_severity_units
end program test_mo_logging
