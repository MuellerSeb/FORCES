program test_mo_os

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4
  use mo_os, only: check_path_exists, check_path_isfile, check_path_isdir, path_splitext, path_split, &
    path_basename, path_dirname, path_root, path_stem, path_ext, path_isabs, path_isroot, path_join, path_normpath, &
    path_abspath, get_cwd, change_dir, path_as_posix, path_as_windows, path_as_native, curdir, pardir, devnull

  implicit none

  type(test_suite) :: suite
  call suite%run('exists', test_exists)
  call suite%run('isfile', test_isfile)
  call suite%run('isdir', test_isdir)
  call suite%run('splitext', test_splitext)
  call suite%run('split', test_split)
  call suite%run('isabs', test_isabs)
  call suite%run('join', test_join)
  call suite%run('normpath', test_normpath)
  call suite%run('abspath', test_abspath)
  call suite%run('change_dir', test_change_dir)
  call suite%run('posix', test_posix)
  call suite%run('windows', test_windows)
  call suite%run('native', test_native)
  call suite%finish()

contains

  !> \brief Check whether files and directories exist.
  subroutine test_exists(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    logical :: r1, r2, r3, r4, r5, r6

    call check_path_exists('./files/empty.txt', answer=r1)
    call check_path_exists('./files', answer=r2)
    call check_path_exists('./files/.', answer=r3)
    call check_path_exists('xxx', verbose=.false., answer=r4)
    call check_path_exists('./files_withtypo/.', verbose=.false., answer=r5)
    call check_path_exists('./empty_withtypo.txt', verbose=.false., answer=r6)

    call test%assert_true(r1, './files/empty.txt')
    call test%assert_true(r2, './files')
    call test%assert_true(r3, './files/.')
    call test%assert_false(r4, 'xxx')
    call test%assert_false(r5, './files_withtypo/.')
    call test%assert_false(r6, './empty_withtypo.txt')

  end subroutine test_exists

  !> \brief Distinguish files from directories and missing paths.
  subroutine test_isfile(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    logical :: r1, r3, r4, r5, r6

    call check_path_isfile('./files/empty.txt', answer=r1)
    call check_path_isfile('../pf_tests', verbose=.false., answer=r3)
    call check_path_isfile('../pf_tests/', verbose=.false., answer=r4)
    call check_path_isfile('../files/.', verbose=.false., answer=r5)
    call check_path_isfile('./empty.txt', verbose=.false., answer=r6)

    call test%assert_true(r1, './files/empty.txt')
    call test%assert_false(r3, '../pf_tests')
    call test%assert_false(r4, '../pf_tests/')
    call test%assert_false(r5, '../files/.')
    call test%assert_false(r6, './empty.txt')

  end subroutine test_isfile

  !> \brief Distinguish directories from files and missing paths.
  subroutine test_isdir(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    logical :: r1, r2, r3, r4, r5, r6

    call check_path_isdir('./files/.', answer=r1)
    call check_path_isdir('./files/', answer=r2)
    call check_path_isdir('./files', answer=r3)
    call check_path_isdir('../../README', verbose=.false., answer=r4)
    call check_path_isdir('./files/empty.txt', verbose=.false., answer=r5)
    call check_path_isdir('./pf_tests', verbose=.false., answer=r6)

    call test%assert_true(r1, './files/.')
    call test%assert_true(r2, './files/')
    call test%assert_true(r3, './files')
    call test%assert_false(r4, '../../README')
    call test%assert_false(r5, './files/empty.txt')
    call test%assert_false(r6, './pf_tests')

  end subroutine test_isdir

  !> \brief Split filename extensions from paths.
  subroutine test_splitext(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(len=100) :: root1, root2, root3, root4
    character(len=100) :: ext1, ext2, ext3, ext4

    call path_splitext('./files/namelist.txt',root1,ext1)
    call path_splitext('./.',root2,ext2)
    call path_splitext('../../README',root3,ext3)
    call path_splitext('a\b.txt',root4,ext4)

    call test%assert_equal(trim(root1), './files/namelist')
    call test%assert_equal(trim(ext1), '.txt')
    call test%assert_equal(trim(root2), './.')
    call test%assert_equal(trim(ext2), '')
    call test%assert_equal(trim(root3), '../../README')
    call test%assert_equal(trim(ext3), '')
    call test%assert_equal(trim(root4), 'a/b')
    call test%assert_equal(trim(ext4), '.txt')

  end subroutine test_splitext

  !> \brief Split paths into directory and filename components.
  subroutine test_split(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(len=100) :: path, stem, ext, root
    character(len=100) :: head1, head2, head3, head4
    character(len=100) :: tail1,tail2,tail3,tail4

    path = '/home/user/Desktop/file.txt'
    call path_split(path, head1, tail1)
    call path_split('/home/user/Desktop/', head2, tail2)
    call path_split('file.txt', head3, tail3)
    call path_split('C:\tmp\file.txt', head4, tail4)

    call test%assert_equal(head1, '/home/user/Desktop')
    call test%assert_equal(tail1, 'file.txt')
    call test%assert_equal(head2, '/home/user/Desktop')
    call test%assert_equal(tail2, '')
    call test%assert_equal(head3, '')
    call test%assert_equal(tail3, 'file.txt')
    call test%assert_equal(head4, 'C:/tmp')
    call test%assert_equal(tail4, 'file.txt')

    tail1 = path_basename(path)
    head1 = path_dirname(path)
    call test%assert_equal(head1, '/home/user/Desktop')
    call test%assert_equal(tail1, 'file.txt')

    ! other splitting routines
    root = path_root(path)
    stem = path_stem(path)
    ext = path_ext(path)

    call test%assert_equal(root, '/home/user/Desktop/file')
    call test%assert_equal(stem, 'file')
    call test%assert_equal(ext, '.txt')


  end subroutine test_split

  !> \brief Recognize absolute paths and filesystem roots.
  subroutine test_isabs(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_true(path_isabs("/a"))
    call test%assert_true(path_isabs("C:/"))
    call test%assert_true(path_isabs("C:/tmp"))
    call test%assert_true(path_isabs("//server/share"))
    call test%assert_false(path_isabs("C:"))
    call test%assert_false(path_isabs("a"))
    call test%assert_false(path_isabs(""))
    call test%assert_true(path_isroot("C:/"))
    call test%assert_false(path_isroot("C:"))
    call test%assert_false(path_isroot("C:/tmp"))

  end subroutine test_isabs

  !> \brief Join path components and handle absolute components.
  subroutine test_join(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(path_join("/a"), "/a")
    call test%assert_equal(path_join(["/a", "b ", "c "]), "/a/b/c")
    call test%assert_equal(path_join("/a", "b", "c"), "/a/b/c")
    call test%assert_equal(path_join(["/a/", "b  ", "c  "]), "/a/b/c")
    call test%assert_equal(path_join("/a/", "b", "c"), "/a/b/c")
    call test%assert_equal(path_join("/a", "b", "/c"), "/c")
    call test%assert_equal(path_join(["/a", "b ", "/c"]), "/c")
    call test%assert_equal(path_join("C:\tmp", "x"), "C:/tmp/x")

  end subroutine test_join

  !> \brief Normalize paths with redundant separators and segments.
  subroutine test_normpath(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(path_normpath('here/..'), ".")
    call test%assert_equal(path_normpath('///../..'), "/")
    call test%assert_equal(path_normpath('//../..'), "//")
    call test%assert_equal(path_normpath('a//b'), "a/b")
    call test%assert_equal(path_normpath('a/./b'), "a/b")
    call test%assert_equal(path_normpath('a/b/'), "a/b")
    call test%assert_equal(path_normpath('a/foo/../b//'), "a/b")
    call test%assert_equal(path_normpath('a\foo\..\b'), "a/b")
    call test%assert_equal(path_normpath('./.././..//'), "../..")
    call test%assert_equal(path_normpath(''), ".")

  end subroutine test_normpath

  !> \brief Resolve paths relative to the working directory.
  subroutine test_abspath(test)
    use mo_os, only: max_path_len

    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(len=max_path_len) :: cwd

    call get_cwd(cwd)
    call test%assert_equal(path_abspath(curdir), trim(cwd))
    call test%assert_equal(path_abspath(pardir), path_dirname(cwd))
    call test%assert_equal(path_abspath("forces/.."), trim(cwd))
    call test%assert_equal(path_abspath(cwd), trim(cwd))

  end subroutine test_abspath

  !> \brief Change and restore the working directory and report missing paths.
  subroutine test_change_dir(test)
    use mo_os, only: max_path_len

    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(len=max_path_len) :: cwd, parent, cwd2, parent2, cwd_dir, cwd3, cwd4
    integer(i4) :: status

    call get_cwd(cwd)                            ! here we are
    cwd_dir = path_basename(cwd)                 ! current folder name
    parent = path_abspath(pardir)                ! absolute parent path
    call change_dir(pardir)                      ! enter parent
    call get_cwd(parent2)                        ! here we are now
    cwd2 = path_abspath(cwd_dir)                 ! absolute sub-folder path
    call change_dir(cwd_dir, raise=.false.)      ! go there
    call get_cwd(cwd3, raise=.false.)            ! we should be back again
    call change_dir(curdir)                      ! do we stay here?
    call get_cwd(cwd4)                           ! hope so
    call change_dir("path-does-not-exist", status=status, raise=.false., verbose=.false.)

    call test%assert_equal(trim(cwd2), trim(cwd))
    call test%assert_equal(trim(cwd3), trim(cwd))
    call test%assert_equal(trim(cwd4), trim(cwd))
    call test%assert_equal(trim(parent2), trim(parent))
    call test%assert_true(status /= 0)

  end subroutine test_change_dir

  !> \brief Convert paths to POSIX separators.
  subroutine test_posix(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(path_as_posix("\a\b"), "/a/b")
    call test%assert_equal(path_as_posix("C:\tmp\x"), "C:/tmp/x")
    call test%assert_equal(path_as_posix("\\server\share\x"), "//server/share/x")

  end subroutine test_posix

  !> \brief Convert paths to Windows separators.
  subroutine test_windows(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    call test%assert_equal(path_as_windows("/a/b"), "\a\b")
    call test%assert_equal(path_as_windows("C:/tmp/x"), "C:\tmp\x")
    call test%assert_equal(path_as_windows("//server/share/x"), "\\server\share\x")

  end subroutine test_windows

  !> \brief Convert paths to the platform-native separator.
  subroutine test_native(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    if (devnull == "NUL") then
      call test%assert_equal(path_as_native("/a/b"), "\a\b")
    else
      call test%assert_equal(path_as_native("\a\b"), "/a/b")
    end if

  end subroutine test_native

end program test_mo_os
