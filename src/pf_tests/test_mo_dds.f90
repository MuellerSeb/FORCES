module test_mo_dds_cases

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, i8, dp
  use mo_dds,  only: dds, mdds
  use mo_opt_functions,    only: griewank
  use mo_optimizee, only: function_optimizee
#ifdef MPI
  use mpi_f08, only: MPI_COMM_SELF, MPI_Finalize, MPI_Init, MPI_Initialized
#endif

  implicit none

  integer(i4), parameter :: np = 10

  ! Input to DDS
  real(dp),    dimension(np)   :: dv_ini   ! inital value of decision variables
  real(dp),    dimension(np,2) :: dv_range ! Min/max values of decision variables

  ! Optional Input to DDS
  real(dp)                     :: r_val    ! DDS perturbation parameter (-> 0.2 by default)
  integer(i8) :: seed                      ! User seed to initialise the random number generator
  integer(i8) :: nIterMax                  ! Maximum number of iteration or function evaluation
  logical     :: to_max                    ! Maximization or minimization of function

  ! Output of DDS
  real(dp), dimension(np) :: dv_opt        ! Best value of decision variables

  type(function_optimizee) :: objective

  private
  public :: run_tests

contains

  !> \brief Run the standalone test suite.
  subroutine run_tests()
    type(test_suite) :: suite
    call suite%run('dds', test_dds)
    call suite%run('mdds', test_mdds)
    call suite%finish()
  end subroutine run_tests

  !> \brief Check DDS convergence, history, and MPI agreement.
  subroutine test_dds(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp) :: costbest
    real(dp), allocatable :: history(:)
#ifdef MPI
    logical :: initialized
    real(dp) :: mpi_opt(np), mpi_costbest
    real(dp), allocatable :: mpi_history(:)
#endif

    write(*,*) '--------------------------------------------------'
    write(*,*) '  Dynamically Dimensioned Search (DDS) Algorithm  '
    write(*,*) '         version 1.1 - by Bryan Tolson            '
    write(*,*) '--------------------------------------------------'

    dv_ini        = (/ -.226265E+01, -.130187E+01, -.151219E+01, 0.133983E+00, 0.988159E+00, &
                      -.495074E+01, -.126574E+02, 0.572684E+00, 0.303864E+01, 0.343031E+01 /)
    dv_range(:,1) = (/ -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0 /)
    dv_range(:,2) = (/ 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0 /)
    r_val    = 0.20_dp
    nIterMax = 100000_i8
    to_max   = .False.
    seed     = 123456789_i8

    objective%func_pointer => griewank
    dv_opt = dds(objective, dv_ini, dv_range, r=r_val, seed=seed, maxiter=nIterMax, maxit=to_max, &
        funcbest=costbest, history=history)

    ! Griewank has a global minimum of zero and several nearby local minima.
    call test%assert_true(costbest < 0.10_dp * griewank(dv_ini), 'DDS should close at least 90% of the objective gap')
    call test%assert_true(all(dv_opt >= dv_range(:,1) .and. dv_opt <= dv_range(:,2)))
    call test%assert_close(costbest, griewank(dv_opt), 1.e-12_dp, 'Cost at the returned optimum')
    call test%assert_true(allocated(history), 'DDS history was allocated')
    if (allocated(history)) then
      call test%assert_equal(size(history, kind=i8), nIterMax)
      if (size(history, kind=i8) >= nIterMax) call test%assert_equal(history(nIterMax), costbest)
    end if

#ifdef MPI
    call MPI_Initialized(initialized)
    if (.not. initialized) call MPI_Init()
    mpi_opt = dds(objective, dv_ini, dv_range, r=r_val, seed=seed, maxiter=nIterMax, maxit=to_max, &
        comm=MPI_COMM_SELF, funcbest=mpi_costbest, history=mpi_history)
    if (.not. initialized) call MPI_Finalize()

    call test%assert_equal(mpi_opt, dv_opt)
    call test%assert_equal(mpi_costbest, costbest)
    call test%assert_true(allocated(mpi_history), 'MPI DDS history was allocated')
    if (allocated(mpi_history) .and. allocated(history)) call test%assert_equal(mpi_history, history)
#endif

  end subroutine test_dds

  !> \brief Check modified DDS convergence and history.
  subroutine test_mdds(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    real(dp) :: costbest
    real(dp), allocatable :: history(:)

    dv_ini        = (/ -.226265E+01, -.130187E+01, -.151219E+01, 0.133983E+00, 0.988159E+00, &
                     -.495074E+01, -.126574E+02, 0.572684E+00, 0.303864E+01, 0.343031E+01 /)
    dv_range(:,1) = (/ -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0, -600.0 /)
    dv_range(:,2) = (/ 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0, 600.0 /)
    r_val    = 0.20_dp
    nIterMax = 100000_i8
    to_max   = .False.
    seed     = 123456789_i8
    objective%func_pointer => griewank
    dv_opt = mdds(objective, dv_ini, dv_range, seed=seed, maxiter=nIterMax, maxit=to_max, &
        funcbest=costbest, history=history)

    call test%assert_true(costbest < 0.04_dp * griewank(dv_ini), 'MDDS should close at least 96% of the objective gap')
    call test%assert_true(all(dv_opt >= dv_range(:,1) .and. dv_opt <= dv_range(:,2)))
    call test%assert_close(costbest, griewank(dv_opt), 1.e-12_dp, 'Cost at the returned optimum')
    call test%assert_true(allocated(history), 'MDDS history was allocated')
    if (.not. allocated(history)) return
    call test%assert_equal(size(history, kind=i8), nIterMax)
    if (size(history, kind=i8) >= nIterMax) call test%assert_true(history(nIterMax) <= costbest)

  end subroutine test_mdds

end module test_mo_dds_cases

program test_mo_dds
  use test_mo_dds_cases, only: run_tests
  implicit none

  call run_tests()
end program test_mo_dds
