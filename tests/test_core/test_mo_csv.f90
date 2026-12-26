program test_mo_csv
  use mo_unittest, only: test_case, test_suite
  use mo_csv, only: csv_table, csv_dialect, CSV_OK, CSV_ERR_IO, CSV_ERR_DIALECT, CSV_ERR_SYNTAX, CSV_ERR_SHAPE, &
    CSV_ERR_HEADER, CSV_ERR_STATE
  use mo_kind, only: i4, i8, dp
  use mo_string, only: string, STRING_OK, STRING_ERR_SYNTAX

  implicit none

  character, parameter :: lf = achar(10), cr = achar(13), tab = achar(9)
  character(*), parameter :: bom = char(239) // char(187) // char(191)

  type(test_suite) :: suite
  call suite%run('empty_and_header_only', test_empty_and_header_only)
  call suite%run('exact_text_and_roundtrip', test_exact_text_and_roundtrip)
  call suite%run('record_and_field_growth', test_record_and_field_growth)
  call suite%run('chunk_boundaries', test_chunk_boundaries)
  call suite%run('custom_dialect_and_io_errors', test_custom_dialect_and_io_errors)
  call suite%run('read_failure_preserves_state', test_read_failure_preserves_state)
  call suite%run('column_lookup', test_column_lookup)
  call suite%run('native_slice_conversion', test_native_slice_conversion)
  call suite%run('write_caller_built_table', test_write_caller_built_table)
  call suite%run('invalid_write_preserves_destination', test_invalid_write_preserves_destination)
  call suite%finish()

contains

  !> \brief Read, write, and clear empty and header-only tables.
  subroutine test_empty_and_header_only(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    integer :: stat

    call test%assert_false(allocated(table%data))
    call test%assert_equal(table%nrows(), 0_i4)
    call test%assert_equal(table%ncols(), 0_i4)
    call put_bytes('csv-empty.csv', '')
    call table%read('csv-empty.csv', header=.false.)
    call test%assert_true(allocated(table%data))
    call test%assert_equal(table%nrows(), 0_i4)
    call test%assert_equal(table%ncols(), 0_i4)
    call test%assert_false(allocated(table%header))
    if (allocated(table%data)) call test%assert_equal(shape(table%data), [0, 0])
    call table%write('csv-empty-out.csv')
    call test%assert_equal(len(get_bytes('csv-empty-out.csv')), 0)

    call table%read('csv-empty.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_HEADER)
    call test%assert_true(allocated(table%data))
    if (allocated(table%data)) call test%assert_equal(shape(table%data), [0, 0])

    call put_bytes('csv-header-only.csv', lf // 'name,detail ' // cr)
    call table%read('csv-header-only.csv')
    call test%assert_true(allocated(table%header))
    call test%assert_equal(table%nrows(), 0_i4)
    call test%assert_equal(table%ncols(), 2_i4)
    if (.not. allocated(table%header)) return
    call test%assert_equal(size(table%header), 2)
    if (size(table%header) /= 2) return
    call test%assert_equal(table%col_index('detail'), 2_i4)
    call test%assert_true(table%header(1)%equals('name', exact=.true.))
    call test%assert_true(table%header(2)%equals('detail ', exact=.true.))
    call table%write('csv-header-only-out.csv')
    call test%assert_equal(get_bytes('csv-header-only-out.csv'), 'name,detail ' // lf)
    call table%clear()
    call test%assert_false(allocated(table%data))
    call test%assert_false(allocated(table%header))
  end subroutine test_empty_and_header_only

  !> \brief Preserve quoted fields and exact text through a CSV round trip.
  subroutine test_exact_text_and_roundtrip(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table, reread
    type(string), allocatable :: fields(:, :), names(:)
    character(:), allocatable :: text
    character(*), parameter :: input = bom // '"' // bom // 'clé ",note' // cr // lf // &
      '0042,"comma, ""quote""' // cr // lf // 'two' // cr // 'three"' // lf // cr // &
      '# text,!literal' // cr // '  ,' // lf // '"",""'

    call put_bytes('csv-exact.csv', input)
    call table%read('csv-exact.csv')
    call test%assert_equal(table%nrows(), 4_i4)
    call test%assert_equal(table%ncols(), 2_i4)
    call test%assert_true(allocated(table%header), "parsed CSV header allocated")
    if (.not. allocated(table%header)) return
    call test%assert_equal(size(table%header), 2)
    if (size(table%header) /= 2) return
    if (table%nrows() /= 4_i4 .or. table%ncols() /= 2_i4) return
    names = table%header
    call test%assert_true(names(1)%equals(bom // 'clé ', exact=.true.))
    fields = table%data
    call test%assert_true(fields(1, 1)%equals('0042', exact=.true.))
    call test%assert_true(fields(1, 2)%equals('comma, "quote"' // cr // lf // 'two' // cr // 'three', exact=.true.))
    call test%assert_true(fields(2, 1)%equals('# text', exact=.true.))
    call test%assert_true(fields(2, 2)%equals('!literal', exact=.true.))
    call test%assert_true(fields(3, 1)%equals('  ', exact=.true.))
    call test%assert_true(fields(3, 2)%is_empty())
    call test%assert_true(all(fields(4, :)%is_empty()))
    fields(1, 1) = 'changed'
    names(1) = 'changed'
    call test%assert_true(table%data(1, 1)%equals('0042', exact=.true.))
    call test%assert_true(table%header(1)%equals(bom // 'clé ', exact=.true.))
    call table%write('csv-exact-out.csv')
    text = get_bytes('csv-exact-out.csv')
    call test%assert_true(index(text, '"' // bom // 'clé ",note' // lf) == 1)
    call reread%read('csv-exact-out.csv')
    call test%assert_equal(reread%nrows(), 4_i4)
    call test%assert_equal(reread%ncols(), 2_i4)
    call test%assert_true(allocated(reread%header), "round-trip CSV header allocated")
    if (.not. allocated(reread%header)) return
    call test%assert_equal(size(reread%header), 2)
    if (size(reread%header) /= 2) return
    if (reread%nrows() /= 4_i4 .or. reread%ncols() /= 2_i4) return
    call test%assert_true(reread%header(1)%equals(bom // 'clé ', exact=.true.))
    call test%assert_true(reread%data(1, 2)%equals('comma, "quote"' // cr // lf // 'two' // cr // 'three', exact=.true.))
    call table%clear()
    call test%assert_true(fields(3, 1)%equals('  ', exact=.true.))

    call put_bytes('csv-single-empty.csv', lf // '""' // cr // lf // ' ' // cr // lf)
    call table%read('csv-single-empty.csv', header=.false.)
    call test%assert_equal(table%nrows(), 2_i4)
    call table%write('csv-single-empty-out.csv')
    call test%assert_equal(get_bytes('csv-single-empty-out.csv'), '""' // lf // ' ' // lf)
  end subroutine test_exact_text_and_roundtrip

  !> \brief Read tables beyond the initial row and column capacity.
  subroutine test_record_and_field_growth(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    character(*), parameter :: first = '1,2,3,4,5,6,7,8,9,10,11,12'
    character(*), parameter :: last = '12,11,10,9,8,7,6,5,4,3,2,1'
    character(:), allocatable :: output

    call put_bytes('csv-growth.csv', repeat(first // cr // lf, 25) // last)
    call table%read('csv-growth.csv', header=.false.)
    call test%assert_equal(table%nrows(), 26_i4)
    call test%assert_equal(table%ncols(), 12_i4)

    call table%write('csv-growth-out.csv')
    output = get_bytes('csv-growth-out.csv')
    call test%assert_true(output == repeat(first // lf, 25) // last // lf)
  end subroutine test_record_and_field_growth

  !> \brief Read quoted and unquoted CSV fields across input chunks.
  subroutine test_chunk_boundaries(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    character(:), allocatable :: padding, text

    padding = repeat('x', 65534)
    call put_bytes('csv-chunks.csv', '"' // padding // '""' // padding // cr // lf // ' tail  "' // lf // '"next"')
    call table%read('csv-chunks.csv', header=.false.)
    call test%assert_equal(table%nrows(), 2_i4)
    call test%assert_equal(table%ncols(), 1_i4)
    if (table%nrows() /= 2_i4 .or. table%ncols() /= 1_i4) return
    text = table%data(1, 1)%str()
    call test%assert_equal(len(text), len(padding) * 2 + 10)
    call test%assert_true(text == padding // '"' // padding // cr // lf // ' tail  ')
    text = table%data(2, 1)%str()
    call test%assert_equal(text, 'next')

    call put_bytes('csv-chunks.csv', padding // 'x' // cr // lf // 'y')
    call table%read('csv-chunks.csv', header=.false.)
    call test%assert_equal(table%nrows(), 2_i4)
    call test%assert_equal(table%ncols(), 1_i4)
    if (table%nrows() /= 2_i4 .or. table%ncols() /= 1_i4) return
    text = table%data(2, 1)%str()
    call test%assert_equal(text, 'y')
  end subroutine test_chunk_boundaries

  !> \brief Check custom CSV delimiters, quoting, and I/O errors.
  subroutine test_custom_dialect_and_io_errors(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    type(csv_dialect) :: dialect
    character(:), allocatable :: text
    character(*), parameter :: input = '1' // tab // "'field" // tab // "with ''quotes'''"
    integer :: stat

    dialect = csv_dialect(delimiter=tab, quotechar="'")
    call put_bytes('csv-dialect.csv', input)
    call table%read('csv-dialect.csv', header=.false., dialect=dialect)
    call test%assert_equal(table%nrows(), 1_i4)
    call test%assert_equal(table%ncols(), 2_i4, 'quoted tab stays within the second field')
    if (test%failed()) return
    text = table%data(1, 2)%str()
    call test%assert_equal(text, "field" // tab // "with 'quotes'")
    call table%write('csv-dialect-out.csv', dialect=dialect)
    call test%assert_equal(get_bytes('csv-dialect-out.csv'), input // lf)

    call table%read('csv-dialect.csv', dialect=csv_dialect(delimiter=lf), stat=stat)
    call test%assert_equal(stat, CSV_ERR_DIALECT)
    call table%read('csv-dialect.csv', dialect=csv_dialect(quotechar=cr), stat=stat)
    call test%assert_equal(stat, CSV_ERR_DIALECT)
    call table%write('csv-dialect-out.csv', dialect=csv_dialect(delimiter='"'), stat=stat)
    call test%assert_equal(stat, CSV_ERR_DIALECT)
    call test%assert_equal(get_bytes('csv-dialect-out.csv'), input // lf)
    call table%read('csv-nonexistent-directory/input.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_IO)
    call table%write('csv-nonexistent-directory/output.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_IO)
    call test%assert_equal(table%ncols(), 2_i4)
  end subroutine test_custom_dialect_and_io_errors

  !> \brief Check that a failed read preserves existing CSV data.
  subroutine test_read_failure_preserves_state(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table, cleared
    character(200) :: errmsg
    integer :: stat

    call put_bytes('csv-old.csv', 'id' // lf // '12')
    call table%read('csv-old.csv')
    call put_bytes('csv-malformed.csv', '1,2' // cr // lf // lf // '3')
    call table%read('csv-malformed.csv', stat=stat, errmsg=errmsg)
    call test%assert_equal(stat, CSV_ERR_SHAPE)
    call test%assert_greater(index(errmsg, 'csv-malformed.csv: line 3, record 2: expected 2 fields, found 1'), 0)

    call put_bytes('csv-malformed.csv', '1,"unclosed' // lf // 'continued')
    call table%read('csv-malformed.csv', stat=stat, errmsg=errmsg)
    call test%assert_equal(stat, CSV_ERR_SYNTAX)
    call test%assert_greater(index(errmsg, 'line 1, record 1: unterminated quoted field'), 0)
    call put_bytes('csv-malformed.csv', 'a"b')
    call table%read('csv-malformed.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_SYNTAX)
    call put_bytes('csv-malformed.csv', '"a" ')
    call table%read('csv-malformed.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_SYNTAX)
    call cleared%read('csv-malformed.csv', stat=stat)
    call test%assert_equal(stat, CSV_ERR_SYNTAX)
    call test%assert_false(allocated(cleared%data))
    call test%assert_false(allocated(cleared%header))
    call test%assert_equal(table%nrows(), 1_i4)
    call test%assert_equal(table%ncols(), 1_i4)
    call test%assert_true(allocated(table%header), "previous CSV header retained")
    if (.not. allocated(table%header)) return
    call test%assert_equal(size(table%header), 1)
    if (size(table%header) /= 1) return
    if (table%nrows() /= 1_i4 .or. table%ncols() /= 1_i4) return
    call test%assert_true(table%header(1)%equals('id', exact=.true.))
    call test%assert_true(table%data(1, 1)%equals('12', exact=.true.))
  end subroutine test_read_failure_preserves_state

  !> \brief Resolve column names and report missing or ambiguous names.
  subroutine test_column_lookup(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table, other
    type(string) :: no_names(0)
    integer(i4) :: column
    integer(i4), allocatable :: cols(:)
    character(80) :: errmsg
    character(6) :: short
    integer :: stat

    call put_bytes('csv-names.csv', ' id ,id,id ,ID,' // lf // '1,2,3,4,5')
    call table%read('csv-names.csv')
    column = table%col_index('id', stat=stat, errmsg=errmsg)
    call test%assert_equal(column, -1_i4)
    call test%assert_equal(stat, CSV_ERR_HEADER)
    call test%assert_greater(index(errmsg, 'ambiguous column name "id"'), 0)

    cols = table%col_index(name=[character(8) :: 'ID', ' id', 'ID'], stat=stat, errmsg=errmsg)
    call test%assert_equal(stat, CSV_OK)
    call test%assert_equal(errmsg, '')
    call test%assert_equal(cols, [4_i4, 1_i4, 4_i4])
    call test%assert_equal(table%nrows(), 1_i4)
    call test%assert_equal(table%ncols(), 5_i4)
    if (table%nrows() /= 1_i4 .or. table%ncols() /= 5_i4) return
    if (all(cols == [4_i4, 1_i4, 4_i4])) then
      call test%assert_all(table%data(1, cols) == ['4', '1', '4'])
    end if
    call test%assert_equal(table%col_index(''), 5_i4)

    column = table%col_index(name=string('ID '), stat=stat)
    call test%assert_equal(stat, CSV_OK)
    call test%assert_equal(column, 4_i4)
    other%header = [string('ID  '), string(' id'), string('ID')]
    cols = table%col_index(other%header)
    call test%assert_equal(cols, [4_i4, 1_i4, 4_i4])

    cols = table%col_index([character(2) :: 'ID', 'id'], stat=stat)
    call test%assert_equal(stat, CSV_ERR_HEADER)
    call test%assert_equal(cols, [-1_i4, -1_i4])
    cols = table%col_index([string('ID'), string('id')], stat=stat, errmsg=errmsg)
    call test%assert_equal(stat, CSV_ERR_HEADER)
    call test%assert_equal(cols, [-1_i4, -1_i4])
    call test%assert_greater(index(errmsg, 'ambiguous column name "id"'), 0)
    column = table%col_index('Id', stat=stat, errmsg=short)
    call test%assert_equal(column, -1_i4)
    call test%assert_equal(stat, CSV_ERR_HEADER)
    call test%assert_equal(short, 'unknow')
    cols = table%col_index([character(2) ::], stat=stat)
    call test%assert_equal(stat, CSV_OK)
    call test%assert_equal(size(cols), 0)
    cols = table%col_index(no_names, stat=stat)
    call test%assert_equal(stat, CSV_OK)
    call test%assert_equal(size(cols), 0)

    call table%read('csv-names.csv', header=.false.)
    call test%assert_false(allocated(table%header))
    column = table%col_index('ID', stat=stat)
    call test%assert_equal(column, -1_i4)
    call test%assert_equal(stat, CSV_ERR_HEADER)

    table%header = string(['ID'])
    cols = table%col_index(['ID'], stat=stat)
    call test%assert_equal(cols, [-1_i4])
    call test%assert_equal(stat, CSV_ERR_SHAPE)
    if (allocated(table%data)) deallocate(table%data)
    column = table%col_index('ID', stat=stat)
    call test%assert_equal(column, -1_i4)
    call test%assert_equal(stat, CSV_ERR_STATE)
    allocate(table%data(1, 0:0))
    column = table%col_index('ID', stat=stat)
    call test%assert_equal(column, -1_i4)
    call test%assert_equal(stat, CSV_ERR_SHAPE)
  end subroutine test_column_lookup

  !> \brief Convert selected CSV cells to integer and real arrays.
  subroutine test_native_slice_conversion(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    integer(i4) :: cols(2)
    integer(i8) :: ids(2)
    real(dp) :: values(2, 2)
    integer :: field_stat(2, 2)

    call put_bytes('csv-types.csv', 'id,clay,note' // lf // &
      '2147483648,4,"bad' // lf // 'note"' // lf // '2147483649,wrong,unrelated')
    call table%read('csv-types.csv')
    call test%assert_equal(table%nrows(), 2_i4)
    call test%assert_equal(table%ncols(), 3_i4)
    if (table%nrows() /= 2_i4 .or. table%ncols() /= 3_i4) return
    cols = table%col_index(['id  ', 'clay'])
    call test%assert_equal(cols, [1_i4, 2_i4])
    if (any(cols /= [1_i4, 2_i4])) return
    call table%data(:, cols(1))%get(ids)
    call test%assert_equal(ids, [2147483648_i8, 2147483649_i8])

    call table%data([2_i4, 1_i4], cols)%get(values, stat=field_stat)
    call test%assert_true(all(field_stat(:, 1) == STRING_OK))
    call test%assert_equal(field_stat(1, 2), STRING_ERR_SYNTAX)
    call test%assert_equal(field_stat(2, 2), STRING_OK)
    if (field_stat(1, 1) == STRING_OK) call test%assert_equal(values(1, 1), 2147483649.0_dp)
    if (field_stat(2, 2) == STRING_OK) call test%assert_equal(values(2, 2), 4.0_dp)
  end subroutine test_native_slice_conversion

  !> \brief Write tables with caller-provided arrays and lower bounds.
  subroutine test_write_caller_built_table(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    character(*), parameter :: path = 'csv-built.csv'

    table%header = string(['label', 'value'])
    allocate(table%data(-1:0, 2))
    call test%assert_equal(table%nrows(), 2_i4)
    call test%assert_equal(table%ncols(), 2_i4)
    table%data(-1, 1) = 'first,soil'
    table%data(0, 1) = 'second'
    call table%data(:, 2)%set([12_i4, 34_i4])
    call table%write(path)
    call test%assert_equal(get_bytes(path), 'label,value' // lf // '"first,soil",12' // lf // 'second,34' // lf)

    call table%read(path)
    call test%assert_equal(table%nrows(), 2_i4)
    call test%assert_equal(table%ncols(), 2_i4)
    if (table%nrows() /= 2_i4 .or. table%ncols() /= 2_i4) return
    call test%assert_true(table%data(1, 1)%equals('first,soil', exact=.true.))
    call test%assert_true(table%data(2, 2)%equals('34', exact=.true.))
    deallocate(table%data)
    allocate(table%data(0, 2))
    call test%assert_equal(table%nrows(), 0_i4)
    call test%assert_equal(table%ncols(), 2_i4)
    call table%write(path)
    call test%assert_equal(get_bytes(path), 'label,value' // lf)
  end subroutine test_write_caller_built_table

  !> \brief Preserve a destination file when writing an invalid table.
  subroutine test_invalid_write_preserves_destination(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(csv_table) :: table
    character(*), parameter :: path = 'csv-preserve-destination.csv', original = 'keep this file'
    integer :: stat

    call put_bytes(path, original)
    call table%write(path, stat=stat)
    call test%assert_equal(stat, CSV_ERR_STATE)

    allocate(table%data(1, 0))
    call table%write(path, stat=stat)
    call test%assert_equal(stat, CSV_ERR_SHAPE)
    deallocate(table%data)
    allocate(table%data(0, 2))
    call table%write(path, stat=stat)
    call test%assert_equal(stat, CSV_ERR_SHAPE)
    table%header = string(['id'])
    call table%write(path, stat=stat)
    call test%assert_equal(stat, CSV_ERR_SHAPE)

    call table%clear()
    allocate(table%data(0, 0), table%header(0))
    call table%write(path, stat=stat)
    call test%assert_equal(stat, CSV_ERR_SHAPE)
    call test%assert_equal(get_bytes(path), original)
  end subroutine test_invalid_write_preserves_destination

  subroutine put_bytes(path, bytes)
    character(*), intent(in) :: path, bytes
    integer :: unit

    open(newunit=unit, file=path, status='replace', access='stream', form='unformatted', action='write')
    if (len(bytes) > 0) write(unit) bytes
    close(unit)
  end subroutine put_bytes

  function get_bytes(path) result(bytes)
    character(*), intent(in) :: path
    character(:), allocatable :: bytes
    integer :: unit, length

    open(newunit=unit, file=path, status='old', access='stream', form='unformatted', action='read')
    inquire(unit=unit, size=length)
    allocate(character(length) :: bytes)
    if (length > 0) read(unit) bytes
    close(unit)
  end function get_bytes
end program test_mo_csv
