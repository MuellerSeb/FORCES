program test_mo_mcmc

  use mo_unittest, only: test_case, test_suite
  use mo_kind,       only: dp,i4, i8
  use mo_likelihood, only: setmeas, loglikelihood_dp, loglikelihood_stddev_dp, model_dp
  use mo_mcmc,       only: mcmc, mcmc_stddev
  use mo_moment,     only: mean, stddev
  use mo_optimizee, only: eval_optimizee

  implicit none

  character(len=*), parameter :: sampler_restart = 'mcmc_sampler.restart'

  type(test_suite) :: suite
  call suite%run('mcmc_and_restart', test_mcmc)
  call suite%run('mcmc_stepsize_writes_restart', test_mcmc_stepsize_writes_restart)
  call suite%run('mcmc_stddev', test_mcmc_stddev)
  call suite%finish()

contains

  ! Test MCMC full run
  !> \brief Check posterior dispersion before and after restoring the sampler.
  subroutine test_mcmc(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(eval_optimizee) :: objective
    real(dp) :: p, parabest(3), rangePar(3,2)
    real(dp), allocatable :: mcmc_paras(:,:), burnin_paras(:,:)
    logical :: exists, maskpara(3)
    integer(i8) :: seed

    ! loading the data points observed
    call setmeas()
    call cleanup_file(sampler_restart)

    ! best parameter set found for dataset using e.g. Simlated Annealing or DDS
    parabest = (/ 0.9999815795293934_dp, 2.0035191695594499_dp, 2.8675479872139675_dp /)

    write(*,*) ''
    write(*,*) '---------------------------------------------------------------------------------------------'
    write(*,*) ' (A1) "real" likelihood  (sigma is an error model_dp or given) --> e.g. loglikelihood of mo_likelihood'
    write(*,*) '      full run '
    write(*,*) '---------------------------------------------------------------------------------------------'
    objective%eval_pointer => model_dp
    objective%obj_pointer => loglikelihood_dp
    p = objective%evaluate(parabest)
    write(*,*) 'log-likelihood = ',p

    ! initializing the ranges of parameters
    rangePar(:,1) = -10.0_dp
    rangePar(:,2) =  10.0_dp

    ! which parameter will be sampled
    maskpara = (/ .true., .true., .true. /)

    ! fixing seeds for test case:
    seed = 62001519_i8

    ! starting MCMC:
    !     (1) Burn-in will be performed to optimize settings for MCMC
    !     (2) posterior distribution of the parameters at the minimum (best parameterset)
    !         will be sampled by MCMC
    ! The dedicated NetCDF suite checks temporary chain output.
    call mcmc(objective, parabest, rangePar, mcmc_paras, burnin_paras, &
        ParaSelectMode_in=2_i4, restart=.false., restart_file=sampler_restart, &
        seed_in=seed, loglike_in=.true., maskpara_in=maskpara, printflag_in=.true.)

    call check_dispersion(test, mcmc_paras, "fresh run")

    inquire(file=sampler_restart, exist=exists)
    call test%assert_true(exists, "sampler checkpoint written")
    if (.not. exists) return

    write(*,*) ''
    write(*,*) '---------------------------------------------------------------------------------------------'
    write(*,*) ' (A2) "real" likelihood  (sigma is an error model_dp or given) --> e.g. loglikelihood of mo_likelihood'
    write(*,*) '      RESTART '
    write(*,*) '---------------------------------------------------------------------------------------------'
    ! starting MCMC:
    !     (1) starting from restart file
    objective%eval_pointer => model_dp
    objective%obj_pointer => loglikelihood_dp
    call mcmc(objective, parabest, rangePar, mcmc_paras, burnin_paras, &
        ParaSelectMode_in=2_i4, restart=.true., restart_file=sampler_restart, &
        seed_in=seed, loglike_in=.true., maskpara_in=maskpara, printflag_in=.true.)

    call check_dispersion(test, mcmc_paras, "restarted run")
    call cleanup_file(sampler_restart)

  end subroutine test_mcmc

  !> \brief Write and read a restart file with explicitly supplied step sizes.
  subroutine test_mcmc_stepsize_writes_restart(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    character(len=*), parameter :: stepsize_restart = 'mcmc_stepsize.restart'
    type(eval_optimizee) :: local_objective
    real(dp), dimension(3) :: para, stepsize
    real(dp), dimension(3,2) :: range_par
    real(dp), dimension(:,:), allocatable :: local_mcmc_paras, local_burnin_paras
    logical :: exists

    call setmeas()
    call cleanup_file(stepsize_restart)

    local_objective%eval_pointer => model_dp
    local_objective%obj_pointer => loglikelihood_dp

    para = (/ 0.9999815795293934_dp, 2.0035191695594499_dp, 2.8675479872139675_dp /)
    range_par(:,1) = -10.0_dp
    range_par(:,2) = 10.0_dp
    stepsize = 1.0e-6_dp

    call mcmc(local_objective, para, range_par, local_mcmc_paras, local_burnin_paras, &
        restart=.false., restart_file=stepsize_restart, &
        seed_in=62001519_i8, loglike_in=.true., iter_mcmc_in=100_i4, chains_in=2_i4, &
        stepsize_in=stepsize)

    call test%assert_true(allocated(local_mcmc_paras))
    if (allocated(local_mcmc_paras)) call test%assert_greater(size(local_mcmc_paras, 1), 0)
    inquire(file=stepsize_restart, exist=exists)
    call test%assert_true(exists, "step-size checkpoint written")
    if (.not. exists) return

    call mcmc(local_objective, para, range_par, local_mcmc_paras, local_burnin_paras, &
        restart=.true., restart_file=stepsize_restart, &
        seed_in=62001519_i8, loglike_in=.true., iter_mcmc_in=100_i4, chains_in=2_i4, &
        stepsize_in=stepsize)

    call test%assert_true(allocated(local_mcmc_paras))
    if (allocated(local_mcmc_paras)) call test%assert_greater(size(local_mcmc_paras, 1), 0)

    call cleanup_file(stepsize_restart)

  end subroutine test_mcmc_stepsize_writes_restart

  ! Test MCMC with stddev new
  !> \brief Compare posterior moments against the reference sampler.
  subroutine test_mcmc_stddev(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(eval_optimizee) :: objective
    real(dp) :: p, likeli_new, stddev_new, parabest(3), rangePar(3,2)
    real(dp), allocatable :: mcmc_paras(:,:), burnin_paras(:,:)
    logical :: maskpara(3)
    integer(i8) :: seed
    integer(i4) :: samples

    ! Reference posterior moments from the pre-migration sampler on this fixture.
    real(dp), parameter :: reference_mean(3) = [0.9999781778559107_dp, 2.0038078713380076_dp, 2.8654065450088502_dp]
    real(dp), parameter :: reference_stddev(3) = [6.3209436919767900e-5_dp, 6.6280930370445947e-3_dp, 0.1498533843248984_dp]
    ! Small likelihood differences across compilers change the sampled chain.
    real(dp), parameter :: mean_tolerance_in_stddev = 0.5_dp
    real(dp), parameter :: relative_stddev_tolerance = 0.25_dp
    integer(i4)  :: i

    write(*,*) ''
    write(*,*) '---------------------------------------------------------------------------------------------'
    write(*,*) ' (B) "faked" likelihood (sigma is computed by obs vs model_dp) --> e.g. loglikelihood_stddev of mo_likelihood'
    write(*,*) '---------------------------------------------------------------------------------------------'
    call setmeas()

    parabest = (/ 0.9999815795293934_dp, 2.0035191695594499_dp, 2.8675479872139675_dp /)

    ! your best parameter set should have the largest likelihood
    ! sigma of errors is unknown --> initial guess e.g. 1.0_dp
    !    stddev_new = standard deviation of errors using paraset
    !    likeli_new = likelihood using stddev_new
    objective%eval_pointer => model_dp
    objective%obj_pointer => loglikelihood_stddev_dp
    p = objective%evaluate(parabest,1.0_dp,likeli_new=likeli_new,stddev_new=stddev_new)
    write(*,*) 'guessed log-likelihood = ',p
    write(*,*) 'best log-likelihood    = ',likeli_new

    ! initializing the ranges of parameters
    rangePar(:,1) = -10.0_dp
    rangePar(:,2) =  10.0_dp

    ! which parameter will be sampled
    maskpara = (/ .true., .true., .true. /)

    ! fixing seeds for test case:
    seed = 62001519_i8

    ! starting MCMC:
    !     (1) Burn-in will be performed to optimize settings for MCMC
    !     (2) posterior distribution of the parameters at the minimum (best parameterset)
    !         will be sampled by MCMC
    call mcmc_stddev(objective, parabest, rangePar, mcmc_paras, burnin_paras, &
        ParaSelectMode_in=2_i4, &
        seed_in=seed, loglike_in=.true., maskpara_in=maskpara, printflag_in=.true.)

    if (.not. have_samples(test, mcmc_paras, "estimated deviations")) return

    write(*,*)''
    write(*,*) '--------------------------------------------------'
    write(*,*) 'Results '
    write(*,*) '--------------------------------------------------'
    write(*,*) ''
    write(*,*) 'Number of parameter sets sampled'
    ! number of samples per chain x number of chains
    samples = size(mcmc_paras,1)
    write(*,*) samples

    write(*,*) ''
    write(*,*) 'Mean parameter value +/- standard deviation'
    do i=1,size(parabest)
      if (maskpara(i)) then
          write(*,*) 'para #',i, ' = ',mean(mcmc_paras(:,i)), '+/-',stddev(mcmc_paras(:,i))
      end if
    end do

    write(*,*) ''
    write(*,*) '-----------------------------------'
    do i = 1, size(reference_mean)
      call test%assert_close(mean(mcmc_paras(:,i)), reference_mean(i), mean_tolerance_in_stddev * reference_stddev(i))
      call test%assert_close(stddev(mcmc_paras(:,i)), reference_stddev(i), relative_stddev_tolerance * reference_stddev(i))
    end do

  end subroutine test_mcmc_stddev

  !> \brief Compare the three sampled parameter deviations to the reference.
  subroutine check_dispersion(test, chain, phase)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable, intent(in) :: chain(:,:) !< Sampled parameters.
    character(*), intent(in) :: phase !< Label for the fresh or restarted run.
    real(dp), parameter :: t = 1.e-7_dp
    integer(i4) :: i

    if (.not. have_samples(test, chain, phase)) return
    write(*,*) phase, ': samples = ', size(chain, 1)
    do i=1,size(chain, 2)
      write(*,*) 'para #',i, ' = ',mean(chain(:,i)), '+/-',stddev(chain(:,i))
    end do
    call test%assert_close(stddev(chain(:,1)), 6.9728944572497402E-05_dp, t, phase // ", parameter 1")
    call test%assert_close(stddev(chain(:,2)), 7.3059605334823089E-03_dp, t, phase // ", parameter 2")
    call test%assert_close(stddev(chain(:,3)), 0.1592791307295330_dp, t, phase // ", parameter 3")
  end subroutine check_dispersion

  !> \brief Check that the sampler returned values for all three parameters.
  logical function have_samples(test, chain, phase) result(valid)
    type(test_case), intent(inout) :: test !< Assertion result for this case.
    real(dp), allocatable, intent(in) :: chain(:,:) !< Sampled parameters.
    character(*), intent(in) :: phase !< Label for the run being checked.

    valid = allocated(chain)
    call test%assert_true(valid, phase // ": samples allocated")
    if (.not. valid) return
    call test%assert_equal(size(chain, 2), 3, phase // ": parameter count")
    call test%assert_greater(size(chain, 1), 1, phase // ": enough samples for a deviation")
    valid = size(chain, 2) == 3 .and. size(chain, 1) > 1
  end function have_samples

  subroutine cleanup_file(filename)

    character(len = *), intent(in) :: filename

    logical :: exists

    inquire(file = filename, exist = exists)
    if (exists) then
      open(999, file = filename, status = "old")
      close(999, status = "delete")
    end if

  end subroutine cleanup_file

end program test_mo_mcmc
