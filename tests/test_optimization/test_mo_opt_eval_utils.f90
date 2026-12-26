program test_mo_opt_eval_utils

  use mo_unittest, only: test_case, test_suite
  use mo_opt_eval_utils, only: sim_data_t
  use mo_kind, only : i4, dp

  implicit none

  type(test_suite) :: suite
  call suite%run('sim_data', test_sim_data)
  call suite%finish()

contains

  !> \brief Check simulation data evaluation.
  subroutine test_sim_data(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(sim_data_t), target :: sim_data
    integer(i4), dimension(2) :: shape_2d
    integer(i4), dimension(3) :: shape_3d
    real(dp), dimension(:,:), allocatable :: data_2d
    real(dp), dimension(:,:), pointer :: ptr_2d
    real(dp), dimension(:,:,:), pointer :: ptr_3d

    nullify(ptr_2d, ptr_3d)
    shape_2d = [5, 6]
    allocate(data_2d(5, 6), source=1.0_dp)
    call sim_data % add("dat1", ndim=2)
    call sim_data % allocate("dat1", shape_2d)
    call sim_data % set_data("dat1", data_2d)
    call sim_data % set_pointer("dat1", ptr_2d)
    call test%assert_true(sim_data % has("dat1"), 'Stored variable exists')
    call test%assert_false(sim_data % has("dat2"), 'Missing variable is absent')
    call test%assert_true(associated(ptr_2d), 'Stored two-dimensional data pointer is associated')
    if (associated(ptr_2d)) call test%assert_equal(ptr_2d, data_2d)

    nullify(ptr_2d)
    shape_3d = [2, 3, 4]
    call sim_data % add("dat2", ndim=3, data_shape=shape_3d)
    call sim_data % set_pointer("dat2", ptr_3d)
    call test%assert_true(associated(ptr_3d), 'Stored three-dimensional data pointer is associated')
    if (associated(ptr_3d)) call test%assert_equal(shape(ptr_3d), shape_3d)

  end subroutine test_sim_data

end program test_mo_opt_eval_utils
