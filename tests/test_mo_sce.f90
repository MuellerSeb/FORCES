program test_mo_sce

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only: i4, i8, dp
  use mo_sce, only: sce
  use mo_opt_functions, only: ackley, griewank
  use mo_optimizee, only: function_optimizee
#ifdef MPI
  use mpi_f08, only: MPI_Comm, MPI_COMM_SELF, MPI_Finalize, MPI_Init, MPI_Initialized
#endif

  implicit none

  type(test_suite) :: suite
  call suite%run('sce_ackley', test_sce_ackley)
  call suite%run('sce_griewank', test_sce_griewank)
  call suite%run('sce_griewank_parallel', test_sce_griewank_parallel)
  call suite%finish()

contains

  !> \brief Check SCE convergence and restart with the Ackley function.
  subroutine test_sce_ackley(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(function_optimizee) :: objective

    objective%func_pointer => ackley
    call check_sce(test, objective, 30_i4, 2_i4, 0.02_dp, 'sce_ackley.restart', run_parallel=.false.)

  end subroutine test_sce_ackley

  !> \brief Check SCE convergence and restart with the Griewank function.
  subroutine test_sce_griewank(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(function_optimizee) :: objective
#ifdef MPI
    logical :: initialized
#endif

    objective%func_pointer => griewank
#ifdef MPI
    call MPI_Initialized(initialized)
    if (.not. initialized) call MPI_Init()
#endif

    call check_sce(test, objective, 3_i4, 2_i4, 0.04_dp, 'sce_griewank.restart', run_parallel=.false.)

#ifdef MPI
    call check_sce(test, objective, 3_i4, 2_i4, 0.04_dp, 'sce_griewank_mpi.restart', &
      run_parallel=.false., comm=MPI_COMM_SELF)
    if (.not. initialized) call MPI_Finalize()
#endif

  end subroutine test_sce_griewank

  !> \brief Check parallel SCE convergence with the Griewank function.
  subroutine test_sce_griewank_parallel(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(function_optimizee) :: objective

    objective%func_pointer => griewank
    call check_sce(test, objective, 3_i4, 4_i4, 0.08_dp, 'sce_griewank_parallel.restart', run_parallel=.true.)

  end subroutine test_sce_griewank_parallel

  !> \brief Check minimization and, for serial evaluation, checkpoint restart.
  subroutine check_sce(test, objective, n, complexes, target_cost, checkpoint, run_parallel &
#ifdef MPI
      , comm &
#endif
      )

    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(function_optimizee), intent(inout) :: objective !< Objective function and state.
    integer(i4), intent(in) :: n !< Number of parameters.
    integer(i4), intent(in) :: complexes !< Number of SCE complexes.
    real(dp), intent(in) :: target_cost !< Upper bound for the returned cost.
    character(*), intent(in) :: checkpoint !< Name of the restart file.
    logical, intent(in) :: run_parallel !< Enable parallel objective evaluation.
#ifdef MPI
    type(MPI_Comm), optional, intent(in) :: comm !< MPI worker communicator for this test
#endif

    integer(i8), parameter :: max_evals = 30000_i8
    real(dp), parameter :: tolerance = 1.e-12_dp
    real(dp) :: pini(n), prange(n, 2), opt(n), resumed_opt(n)
    logical :: mask(n)
    real(dp) :: bestf, resumed_bestf
    integer(i8) :: neval, resumed_neval
    real(dp), allocatable :: history(:), resumed_history(:)

    pini = 0.5_dp
    prange(:, 1) = -10.0_dp
    prange(:, 2) = 10.0_dp
    mask = .true.

    opt = sce(objective, pini, prange, mymaxn=max_evals, mymaxit=.false., &
        mykstop=10_i4, mypcento=0.0001_dp, mypeps=0.001_dp, myseed=10987_i8, &
        myngs=complexes, mynpg=2*n+1, mynps=n+1, mynspl=2*n+1, mymings=complexes, &
        myiniflg=1_i4, myprint=0_i4, mymask=mask, myalpha=0.8_dp, mybeta=0.45_dp, &
        tmp_file=checkpoint//'.best', popul_file=checkpoint//'.population', restart_file=checkpoint, &
#ifdef MPI
        comm=comm, &
#endif
        parallel=run_parallel, bestf=bestf, neval=neval, history=history)

    ! Both test functions have a global minimum of zero.
    call test%assert_true(bestf < target_cost, 'SCE should approach the global minimum')
    call test%assert_true(all(opt >= prange(:,1) .and. opt <= prange(:,2)))
    call test%assert_close(bestf, objective%evaluate(opt), tolerance, 'Cost at the returned optimum')
    call test%assert_true(neval > complexes * (2*n+1) .and. neval <= max_evals)
    call test%assert_true(allocated(history), 'SCE history was allocated')
    if (allocated(history)) call test%assert_equal(size(history, kind=i8), neval)

    ! Parallel evaluation order can vary between otherwise identical runs.
    if (run_parallel) return

    resumed_opt = sce(objective, pini, prange, restart=.true., restart_file=checkpoint, &
#ifdef MPI
        comm=comm, &
#endif
        bestf=resumed_bestf, neval=resumed_neval, history=resumed_history)

    call test%assert_equal(resumed_neval, neval)
    call test%assert_close(resumed_bestf, bestf, tolerance)
    call test%assert_close(resumed_opt, opt, tolerance)
    call test%assert_true(allocated(resumed_history), 'Resumed SCE history was allocated')
    if (allocated(resumed_history) .and. allocated(history)) call test%assert_close(resumed_history, history, tolerance)

  end subroutine check_sce

end program test_mo_sce
