program test_mo_cli
  use mo_unittest, only: test_case, test_suite
  use mo_cli, only: cli_parser
  use mo_kind, only: i4
  use mo_message, only: use_log

  implicit none

  type(test_suite) :: suite
  call suite%run('logger_construction_preserves_message_mode', test_logger_construction_preserves_message_mode)
  call suite%run('cli_parser', test_cli_parser)
  call suite%finish()

contains

  !> \brief Check that constructing a parser preserves the message mode.
  subroutine test_logger_construction_preserves_message_mode(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(cli_parser) :: parser
    logical :: saved_use_log

    saved_use_log = use_log
    use_log = .false.
    parser = cli_parser(prog='plain-cli', add_logger_options=.false.)
    call test%assert_false(use_log)
    call test%assert_false(parser%has_option('log-file'))
    parser = cli_parser(prog='logging-cli', add_logger_options=.true.)
    call test%assert_false(use_log)
    call test%assert_true(parser%has_option('log-file'))
    use_log = .true.
    parser = cli_parser(prog='another-logging-cli', add_logger_options=.true.)
    call test%assert_true(use_log)
    parser = cli_parser(prog='another-plain-cli')
    call test%assert_true(use_log)
    use_log = saved_use_log
  end subroutine test_logger_construction_preserves_message_mode

  !> \brief Check parser defaults, aliases, and option metadata.
  subroutine test_cli_parser(test)

    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(cli_parser) :: parser
    integer(i4) :: i

    parser = cli_parser( &
      description="This program has a CLI.", &
      add_help_option=.true., &
      add_version_option=.true., &
      version="1.3")
    call parser%add_option( &
      name="test", &
      s_name="t", &
      has_value=.false., &
      required=.false., &
      help="A beautiful option")
    call parser%add_option("opt")
    call parser%add_option("blank", blank=.true., default="none")
    call parser%parse()

    call test%assert_true(parser%has_help)
    call test%assert_true(parser%has_version)
    call test%assert_true(parser%has_blank_option)

    call test%assert_true(trim(parser%options(1)%name) == "help")
    call test%assert_true(trim(parser%options(1)%s_name) == "h")
    call test%assert_true(trim(parser%options(2)%name) == "version")
    call test%assert_true(trim(parser%options(2)%s_name) == "V")
    call test%assert_true(trim(parser%options(3)%name) == "test")
    call test%assert_true(trim(parser%options(3)%s_name) == "t")

    call test%assert_true(parser%options(3)%has_s_name)
    call test%assert_false(parser%options(4)%has_s_name)

    call test%assert_false(parser%option_was_read("t"))
    call test%assert_false(parser%option_was_read("opt"))
    ! options with default value marked as "read" only when really present
    call test%assert_false(parser%option_was_read("blank"))

    call test%assert_equal(parser%get_blank_option_index(), 5)

    do i=1_i4, parser%cnt_options()
      call test%assert_false(parser%options(i)%required)
    end do

  end subroutine test_cli_parser

end program test_mo_cli
