program forces_consumer
  use mo_netcdf_wrapper, only: NCW_NOERR, ncw_strerror
  implicit none

  if (len_trim(ncw_strerror(NCW_NOERR)) == 0) then
    error stop 'Missing NetCDF status text'
  end if
  print '(a)', 'FORCES fpm consumer check passed.'
end program forces_consumer
