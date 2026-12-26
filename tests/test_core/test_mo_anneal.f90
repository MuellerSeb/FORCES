!> \brief Test objective that tracks annealing evaluations.
module test_mo_anneal
  use mo_kind, only: dp, i4
  use mo_optimizee, only: optimizee
  use mo_message, only: error_message

  implicit none
  private
  public :: counting_objective, start, invalid_cost

  real(dp), parameter :: start(1) = [0.5_dp]
  real(dp), parameter :: invalid_cost = -999.0_dp

  !> \brief Objective with a configurable cost progression and invalid proposals.
  type, extends(optimizee) :: counting_objective
    integer(i4) :: evaluations = 0_i4
    real(dp) :: cost_change = 0.0_dp
    logical :: invalid_proposals = .false.
  contains
    procedure :: evaluate => counting_objective_evaluate
  end type counting_objective

contains

  !> \brief Count an evaluation and compute its test cost.
  function counting_objective_evaluate(self, parameters, sigma, stddev_new, likeli_new) result(value)
    class(counting_objective), intent(inout) :: self
    real(dp), intent(in) :: parameters(:) !< parameter set to evaluate
    real(dp), optional, intent(in) :: sigma !< unused likelihood input
    real(dp), optional, intent(out) :: stddev_new !< unused likelihood output
    real(dp), optional, intent(out) :: likeli_new !< unused likelihood output
    real(dp) :: value

    self%evaluations = self%evaluations + 1_i4
    if (self%evaluations > 3000_i4) call error_message('anneal regression exceeded the evaluation budget')
    if (self%invalid_proposals .and. any(parameters /= start)) then
      value = invalid_cost
    else
      value = 10.0_dp + self%cost_change * real(self%evaluations - 1_i4, dp)
    end if
  end function counting_objective_evaluate

end module test_mo_anneal

program run_mo_anneal_tests

  use mo_unittest, only: test_case, test_suite
  use mo_kind,    only: dp, i4, i8
  use mo_anneal,  only: anneal            !, anneal_valid
  use mo_anneal,  only: GetTemperature    !, GetTemperature_valid
  use mo_cost,    only: range_dp, cost_dp
  use mo_rng, only: get_timeseed
  use mo_optimizee, only: function_optimizee
  use test_mo_anneal, only: counting_objective, start, invalid_cost

  implicit none

  real(dp), parameter :: bounds(1, 2) = reshape([0.0_dp, 1.0_dp], [1, 2])
  integer(i8), parameter :: fixed_seeds(3) = [259_i8, 1259_i8, 2259_i8]

  type(test_suite) :: suite
  call suite%run('small_budget_with_improvement', test_small_budget_with_improvement)
  call suite%run('one_ten_percent_extension', test_one_ten_percent_extension)
  call suite%run('budget_without_improvement', test_budget_without_improvement)
  call suite%run('budget_with_invalid_proposals', test_budget_with_invalid_proposals)
  call suite%run('one_evaluation_budget', test_one_evaluation_budget)
  call suite%run('convergence_before_budget', test_convergence_before_budget)
  call suite%run('anneal_dp', test_anneal_dp)
  call suite%finish()

contains

  subroutine unit_range(paraset, iPar, rangePar)
    real(dp), intent(in) :: paraset(:) !< current parameter set
    integer(i4), intent(in) :: iPar !< parameter index
    real(dp), intent(out) :: rangePar(2) !< lower and upper bounds

    rangePar = bounds(iPar, :)
  end subroutine unit_range

  !> \brief Check a small budget when proposals improve the objective.
  subroutine test_small_budget_with_improvement(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1)
    real(dp), allocatable :: history(:, :)

    objective%cost_change = -0.001_dp
    best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=7_i4, seeds=fixed_seeds, history=history)
    call test%assert_equal(objective%evaluations, 8_i4)
    call check_history(test, history, 1, 7.0_dp)

    objective%evaluations = 0_i4
    best = anneal(objective, start, prange_func=unit_range, nITERmax=7_i4, seeds=fixed_seeds, history=history)
    call test%assert_equal(objective%evaluations, 8_i4)
    call check_history(test, history, 1, 7.0_dp)
  end subroutine test_small_budget_with_improvement

  !> \brief Check that an improving run extends its budget once by ten percent.
  subroutine test_one_ten_percent_extension(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1)
    real(dp), allocatable :: history(:, :)

    objective%cost_change = -0.001_dp
    best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=2000_i4, seeds=fixed_seeds, history=history)
    call test%assert_equal(objective%evaluations, 2200_i4)
    call check_history(test, history, 9, 2199.0_dp)
  end subroutine test_one_ten_percent_extension

  !> \brief Check the evaluation budget without an improvement.
  subroutine test_budget_without_improvement(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1)

    ! At this temperature, uphill moves with these costs are accepted.
    objective%cost_change = 0.01_dp
    best = anneal(objective, start, bounds, temp=1.0e20_dp, nITERmax=7_i4, seeds=fixed_seeds)
    call test%assert_equal(objective%evaluations, 7_i4)
    call test%assert_equal(best, start)
  end subroutine test_budget_without_improvement

  !> \brief Check the evaluation budget when proposals are invalid.
  subroutine test_budget_with_invalid_proposals(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1), costbest

    objective%invalid_proposals = .true.
    best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=7_i4, seeds=fixed_seeds, &
      undef_funcval=invalid_cost, funcbest=costbest)
    call test%assert_equal(objective%evaluations, 7_i4)
    call test%assert_equal(best, start)
    call test%assert_equal(costbest, 10.0_dp)

    objective%evaluations = 0_i4
    best = anneal(objective, start, bounds, nITERmax=7_i4, seeds=fixed_seeds, undef_funcval=invalid_cost, funcbest=costbest)
    call test%assert_equal(objective%evaluations, 7_i4)
    call test%assert_equal(best, start)
    call test%assert_equal(costbest, 10.0_dp)
  end subroutine test_budget_with_invalid_proposals

  !> \brief Check a single allowed evaluation and empty history.
  subroutine test_one_evaluation_budget(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1), costbest
    real(dp), allocatable :: history(:, :)

    best = anneal(objective, start, bounds, nITERmax=1_i4, seeds=fixed_seeds, funcbest=costbest, history=history)
    call test%assert_equal(objective%evaluations, 1_i4)
    call test%assert_equal(best, start)
    call test%assert_equal(costbest, 10.0_dp)
    call test%assert_true(allocated(history), "history allocated")
    if (allocated(history)) call test%assert_equal(shape(history), [0, 2])
  end subroutine test_one_evaluation_budget

  !> \brief Check convergence before the evaluation budget is reached.
  subroutine test_convergence_before_budget(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    type(counting_objective) :: objective
    real(dp) :: best(1)
    real(dp), allocatable :: history(:, :)

    best = anneal(objective, start, bounds, temp=0.01_dp, nITERmax=2000_i4, nST=1_i4, seeds=fixed_seeds, history=history)
    call test%assert_equal(objective%evaluations, 502_i4)
    call check_history(test, history, 2, 501.0_dp)
    call test%assert_equal(best, start)
  end subroutine test_convergence_before_budget

  !> \brief Check annealing against the known reference fit.
  subroutine test_anneal_dp(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), dimension(4)                  :: para
    real(dp)                                :: temperature
    real(dp)                                :: costbest
    real(dp), dimension(size(para,1))       :: parabest

    real(dp)                                :: costbestAll
    real(dp), dimension(size(para,1))       :: parabestAll
    real(dp)                                :: initialCost
    real(dp)                                :: finalCost
    real(dp)                                :: referenceCost
    real(dp)                                :: allowedGap
    ! Coefficients used to generate the observations in cost_dp.
    real(dp), parameter                     :: exact_fit(4) = [1.0_dp, 20.0_dp, 0.2_dp, 0.5_dp]
    real(dp), parameter                     :: max_relative_gap = 0.005_dp
    real(dp)                                :: rangePar(2)
    real(dp)                                :: t = 1.0E-5_dp
    real(dp)                                :: cost_tol

    integer(i4)                             :: i, runs
    ! Before budget accounting, each seeded run used 321,752 evaluations with nITERmax = 150,000.
    integer(i4), parameter                  :: quality_budget = 325000_i4
    integer(i8), dimension(3)               :: seeds
    real(dp)                                :: Tstart, Tend
    real(dp), dimension(:,:), allocatable   :: history
    logical                                 :: within_range

    type(function_optimizee) :: objective

    ! time dependent seeds
    call get_timeseed(seeds(1))
    seeds(2 : 3) = [seeds(1) + 1000_i8, seeds(1) + 2000_i8]
    print*, 'time dependent seeds would be: ', seeds

    runs = 4_i4

    para(1) = 2.0_dp
    para(2) = 10.0_dp
    para(3) = 0.5_dp
    para(4) = 0.4_dp

    objective%func_pointer => cost_dp

    ! Initialization
    print*, '-----------------------------------'
    print*, '   INITIALIZATION                  '
    print*, '-----------------------------------'
    print*, 'Initial parameter set:       ',para
    print*, 'Initial cost function value: ',objective%evaluate(para(:))
    initialCost = objective%evaluate(para(:))
    costbestAll = initialCost
    parabestAll = para(:)
    print*, '-----------------------------------'
    print*, '   INITIAL TEMPERATURE             '
    print*, '-----------------------------------'
    print*, 'Estimation of Initial Temperature: '
    seeds(1) = 854_i8
    seeds(2) = seeds(1) + 1000_i8
    print*, 'seeds used:                        ', seeds(1:2)
    temperature = GetTemperature(objective, para, 0.95_dp, &
        ! optionals
        prange_func=range_dp, &
        samplesize=500_i4, &
        seeds=seeds(1:2), &
        printflag=.true.)

    print*, '-----------------------------------'
    print*, '   SIMULATED ANNEALING             '
    print*, '-----------------------------------'

    ! Run Simulated Annealing <runs> times
    do i=1,runs
      ! Setting the seeds: Only used to generate comparable results for test case
      seeds(1) = int(i,i8)*259_i8
      seeds(2) = seeds(1) + 1000_i8
      seeds(3) = seeds(2) + 1000_i8
      print*, 'seeds used: ', seeds(1:3)
      !
      call cpu_time(Tstart)
      parabest = anneal(objective, para, &
            ! optionals
            prange_func=range_dp, &
            maxit=.false., &
            temp=temperature, &
            seeds=seeds,&
            LEN=250_i4, &
            nST=5_i4, &
            nITERmax=quality_budget, &
            eps=0.00001_dp,&
            acc=0.1_dp,&
            DT=0.90_dp, &
            printflag=.false., &
            funcbest=costbest, history=history, &
            weight=(/ 1.0_dp, 1.0_dp, 1.0_dp, 1.0_dp  /), &
            maskpara=(/ .true., .true., .true., .true. /), &
            undef_funcval=9999.0_dp, &
            ! settings for standard simulated annealing
            reflectionFlag=.False., &
            pertubFlexFlag=.True., &
            changeParaMode=1_i4)
            ! settings for dds generation of new parameter sets
            ! reflectionFlag=.True., &
            ! pertubFlexFlag=.False., &
            ! changeParaMode=3_i4)
      call cpu_time(Tend)
      if (costbestAll .gt. costbest) then
          costbestAll = costbest
          parabestAll = parabest
      end if
      print*,'Run ',i,':   cost = ',costbest,'  (CPU time = ',Tend-Tstart,' sec)'
    end do

    ! Print best overall solutions
    print*, '-----------------------------------'
    print*, 'Best solution found in ',runs,' Runs'
    print*, '   costbest = ', costbestAll
    print*, '   parabest = ', parabestAll

    finalCost = objective%evaluate(parabestAll(:))
    referenceCost = cost_dp(exact_fit)
    allowedGap = max_relative_gap * (initialCost - referenceCost)
    cost_tol = 32.0_dp * epsilon(1.0_dp)
    within_range = .true.
    do i = 1, size(parabestAll, 1)
      call range_dp(parabestAll, i, rangePar)
      within_range = within_range .and. &
          (parabestAll(i) >= rangePar(1) - t) .and. &
          (parabestAll(i) <= rangePar(2) + t)
    end do

    call test%assert_close(costbestAll, finalCost, cost_tol, 'anneal reported cost should match returned parameters')
    call test%assert_close(referenceCost, 0.0_dp, 1.0e-12_dp, 'the reference polynomial should fit the data')
    call test%assert_less_equal(costbestAll - referenceCost, allowedGap, 'anneal should close at least 99.5% of the gap')
    call test%assert_true(within_range, 'anneal should keep the best parameters inside the feasible range')

  end subroutine test_anneal_dp

  !> \brief Check the progress history and the final reported iteration.
  subroutine check_history(test, history, nrows, final_iteration)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable, intent(in) :: history(:,:) !< Iteration and cost history.
    integer, intent(in) :: nrows !< Expected number of progress entries.
    real(dp), intent(in) :: final_iteration !< Expected final iteration.

    call test%assert_true(allocated(history), "history allocated")
    if (.not. allocated(history)) return
    call test%assert_equal(shape(history), [nrows, 2], "history shape")
    if (all(shape(history) == [nrows, 2])) call test%assert_equal(history(nrows, 1), final_iteration)
  end subroutine check_history

end program run_mo_anneal_tests
