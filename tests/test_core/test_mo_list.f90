!> \brief Concrete key fixture for the list test.
module test_mo_list
  use mo_list, only: key_class
  use mo_kind, only: i8
  use mo_message, only: error_message

  implicit none
  private
  public :: ikey

  !> \brief Concrete list key backed by a 64-bit identifier.
  type, extends(key_class) :: ikey
    integer(i8) :: id
  contains
    procedure :: key_equal => key_eq_i8
    procedure :: key_assign => key_assign_i8
  end type ikey

contains

  !> \brief Compare 64-bit identifiers of keys of the same type.
  pure elemental logical function key_eq_i8(this,  that)
    class(ikey), intent(in) :: this
    class(key_class), intent(in) :: that !< Other key supplied through the base interface.
    key_eq_i8 = .false.
    select type (that)
      class is (ikey)
        key_eq_i8 = this%id == that%id
    end select
  end function key_eq_i8

  !> \brief Copy a 64-bit identifier from a key of the same type.
  subroutine key_assign_i8(this,  that)
    class(ikey), intent(inout) :: this
    class(key_class), intent(in) :: that !< Other key supplied through the base interface.
    select type (that)
      type is (ikey)
        this%id = that%id
      class default
        call error_message("ikey: key is not an ikey.")
    end select
  end subroutine key_assign_i8

end module test_mo_list

program run_mo_list_tests
  use mo_unittest, only: test_case, test_suite
  use mo_list, only: list, key_list
  use mo_kind, only: i4, i8
  use test_mo_list, only: ikey

  implicit none

  type(test_suite) :: suite
  call suite%run('list', test_list)
  call suite%finish()

contains

  !> \brief Borrow a typed pointer to a list item until it is removed or replaced.
  subroutine get_type(lst, key, int_val, real_val, char_val)
    class(list), intent(in) :: lst !< List owning the item.
    class(*), intent(in) :: key !< Key used to find the item.
    integer, pointer, intent(out), optional :: int_val !< Integer item, or null if unavailable.
    real, pointer, intent(out), optional :: real_val !< Real item, or null if unavailable.
    character(:), pointer, intent(out), optional :: char_val !< Character item, or null if unavailable.
    class(*), pointer :: p
    ! init to null
    if (present(int_val)) int_val => null()
    if (present(real_val)) real_val => null()
    if (present(char_val)) char_val => null()
    ! get data
    call lst%get(key, p)
    if (associated(p)) then
      select type (p)
        type is (integer)
          if (present(int_val)) int_val => p
        type is (real)
          if (present(real_val)) real_val => p
        type is (character(*))
          if (present(char_val)) char_val => p
      end select
    end if
  end subroutine get_type

  !> \brief Check typed keys, pointer values, copying, removal, and cleanup.
  subroutine test_list(test)
    implicit none
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(list) :: lst, clst, dclst
    type(key_list) :: keys, keys2
    type(ikey) :: k1, k2
    integer, pointer :: ival
    integer(i4) :: i4copy
    real, pointer :: rval
    real, target :: tval
    character(:), pointer :: cval
    character(:), allocatable :: ccopy
    real, parameter :: t = 1000.0 * epsilon(1.0)

    tval = 3.1415

    call lst%add("age", 30)
    call lst%add("year", 1990)
    call lst%add("temp", 27.9)

    call get_type(lst, "age", int_val=ival)
    call get_type(lst, "temp", real_val=rval)

    call test%assert_true(associated(ival), 'associated integer check')
    call test%assert_true(associated(rval), 'associated real check')
    if (associated(ival)) call test%assert_equal(ival, 30, 'lst integer check')
    if (associated(rval)) call test%assert_close(rval, 27.9, t, 'lst real check')

    call get_type(lst, "year", int_val=ival)
    call test%assert_true(associated(ival), "year value associated")
    if (associated(ival)) call test%assert_equal(ival, 1990, 'lst 2nd integer check')

    call lst%remove("year")
    call test%assert_false(lst%has("year"), 'missing key check')
    call lst%remove("age")
    call test%assert_false(lst%has("age"), 'missing key check')

    call lst%add("name", "John")
    call get_type(lst, "name", char_val=cval)
    call test%assert_true(associated(cval), 'associated char check')
    if (associated(cval)) call test%assert_equal(len(cval), 4, 'lst 1st char check')
    if (associated(cval)) call test%assert_equal(cval, "John", 'lst 2nd char check')

    call test%assert_false(lst%has("hobby"), 'missing key check')

    call lst%remove("name")
    call test%assert_false(lst%has("name"), 'missing key check')

    call lst%add(1_i4, "an integer key")
    call lst%add(2_i4, 2.0)

    call get_type(lst, key=1_i4, char_val=cval)
    call test%assert_true(associated(cval), "value for key 1 associated")
    if (associated(cval)) call test%assert_equal(cval, "an integer key", 'int key check')

    call get_type(lst, key=2_i4, real_val=rval)
    call test%assert_true(associated(rval), "value for key 2 associated")
    if (associated(rval)) call test%assert_close(rval, 2.0, t, '2nd int key check')

    call lst%add(2_i4, 4.0, replace=.true.)
    call get_type(lst, key=2_i4, real_val=rval)
    call test%assert_true(associated(rval), "replacement value associated")
    if (associated(rval)) call test%assert_close(rval, 4.0, t, 'replaced item check')
    call test%assert_equal(lst%size(), 3_i4, 'check size is 3')

    ! check key list
    k1 = ikey(20_i8)
    call lst%add(k1, "a beautiful key you have there!")

    keys = lst%keys()
    call test%assert_equal(lst%size(), keys%size(), "key list mirrors list size")
    call test%assert_equal(keys%size(), 4_i4, "number of keys after adding a class key")
    if (keys%size() /= 4_i4) return
    call test%assert_equal(keys%get_type(1_i4), "str", 'check string key type')
    call test%assert_equal(keys%get_type(2_i4), "int", 'check integer key type')
    call test%assert_equal(keys%get_type(3_i4), "int", 'check integer key type')
    call test%assert_equal(keys%get_type(4_i4), "cls", 'check class key type')

    if (keys%get_type(1_i4) == "str") then
      call keys%get_key(1_i4, ccopy)
      call test%assert_true(allocated(ccopy), "copied string key allocated")
      if (allocated(ccopy)) call test%assert_equal(ccopy, "temp", 'check str keys match')
    end if
    if (keys%get_type(2_i4) == "int") then
      call keys%get_key(2_i4, i4copy)
      call test%assert_equal(i4copy, 1_i4, 'check int keys match')
    end if
    if (keys%get_type(3_i4) == "int") then
      call keys%get_key(3_i4, i4copy)
      call test%assert_equal(i4copy, 2_i4, 'check int keys match')
    end if
    if (keys%get_type(4_i4) /= "cls") return
    call keys%get_key(4_i4, k2)
    call test%assert_true(k1==k2, 'check ikey keys match')
    keys2 = keys ! check assignment
    call keys%destroy()
    call test%assert_equal(keys%size(), 0_i4, 'check size is 0')
    call test%assert_equal(keys2%size(), 4_i4, 'check size is number of keys')

    call lst%add_target("target", tval)
    call lst%get_keys(keys2)
    clst = lst
    call lst%deepcopy(dclst)
    call clst%get_keys(keys)
    call test%assert_true(keys==keys2, 'check copied list keys')
    call test%assert_true(keys.eqv.keys2, 'check copied list keys eqv')
    call keys%destroy()
    call dclst%get_keys(keys)
    call test%assert_true(keys==keys2, 'check deep copied list keys')
    call test%assert_true(keys.eqv.keys2, 'check deep copied list keys eqv')
    call test%assert_equal(clst%size(), 5_i4, 'check copied list size is 5')
    call test%assert_equal(dclst%size(), 5_i4, 'check deep copied list size is 5')

    call keys%destroy()
    call keys2%destroy()

    call keys%add(1_i4, "test1")
    call keys%add(2_i4, "test2")
    call keys2%add(1_i4, "test2")
    call keys2%add(2_i4, "test1")
    call test%assert_false(keys==keys2, 'check eqv key lists not eq')
    call test%assert_true(keys.eqv.keys2, 'check eqv key lists')

    call clst%destroy()
    call dclst%destroy()

    call lst%remove("target")
    call lst%remove("temp")
    call lst%remove(2_i4)
    call lst%remove(1_i4)
    call lst%remove(k2)

    call test%assert_false(lst%has("age"), 'missing key check')
    call test%assert_false(lst%has("year"), 'missing key check')
    call test%assert_false(lst%has("temp"), 'missing key check')
    call test%assert_false(lst%has("name"), 'missing key check')
    call test%assert_false(lst%has(1_i4), 'missing key check')
    call test%assert_false(lst%has(2_i4), 'missing key check')
    call test%assert_equal(lst%size(), 0_i4, 'check size is zero')

    call lst%add_target("target", tval)
    call get_type(lst, key="target", real_val=rval)
    call test%assert_true(associated(rval), "borrowed target associated")
    if (associated(rval)) then
      call test%assert_close(rval, tval, t, 'target item check')
      tval = 4.0
      call test%assert_close(rval, tval, t, '2nd target item check')
    end if
    call lst%remove("target")
    call test%assert_false(lst%has("target"), 'missing key check')

    k1 = ikey(20_i8)
    call lst%add(k1, "a beautiful key you have there!")
    call test%assert_true(lst%has(k1), 'type key check')
    call lst%remove(k1)
    call test%assert_false(lst%has(k1), '2nd type key check')

    call lst%add(10_i4, "a last entry to say goodbye and check the destroyer")

  end subroutine test_list

end program run_mo_list_tests
