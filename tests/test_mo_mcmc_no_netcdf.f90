program test_mo_mcmc_no_netcdf

  use mo_unittest, only: test_case, test_suite
  use mo_kind, only : dp, i4, i8
  use mo_likelihood, only : setmeas, loglikelihood_stddev_dp, model_dp
  use mo_mcmc, only : mcmc_stddev
  use mo_optimizee, only : eval_optimizee

  implicit none

  type(test_suite) :: suite
  call suite%run('tmp_file_without_netcdf_warns_and_writes_no_files', test_tmp_file_without_netcdf_warns_and_writes_no_files)
  call suite%finish()

contains

  !> \brief Check that the sampler writes no temporary chains without NetCDF.
  subroutine test_tmp_file_without_netcdf_warns_and_writes_no_files(test)
    type(test_case), intent(inout) :: test !< Assertion result for this case.

    type(eval_optimizee) :: objective
    real(dp), dimension(3) :: para, stepsize
    real(dp), dimension(3, 2) :: range_par
    real(dp), dimension(:, :), allocatable :: mcmc_paras, burnin_paras
    logical :: exists

    call cleanup_file("1_mcmc_no_netcdf_tmp.nc")
    call cleanup_file("2_mcmc_no_netcdf_tmp.nc")
    call setmeas()

    objective%eval_pointer => model_dp
    objective%obj_pointer => loglikelihood_stddev_dp
    para = [0.9999815795293934_dp, 2.0035191695594499_dp, 2.8675479872139675_dp]
    range_par(:, 1) = -10.0_dp
    range_par(:, 2) = 10.0_dp

    stepsize = 0.0_dp

    call mcmc_stddev(objective, para, range_par, mcmc_paras, burnin_paras, &
            tmp_file = "mcmc_no_netcdf_tmp.nc", seed_in = 62001519_i8, loglike_in = .true., &
            iter_mcmc_in = 4_i4, chains_in = 2_i4, stepsize_in = stepsize)

    inquire(file = "1_mcmc_no_netcdf_tmp.nc", exist = exists)
    call test%assert_false(exists)
    inquire(file = "2_mcmc_no_netcdf_tmp.nc", exist = exists)
    call test%assert_false(exists)

  end subroutine test_tmp_file_without_netcdf_warns_and_writes_no_files

  subroutine cleanup_file(filename)

    character(len = *), intent(in) :: filename

    logical :: exists

    inquire(file = filename, exist = exists)
    if (exists) then
      open(999, file = filename, status = "old")
      close(999, status = "delete")
    end if

  end subroutine cleanup_file

end program test_mo_mcmc_no_netcdf
