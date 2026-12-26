add_forces_unittests()

if(FORCES_WITH_NETCDF)
  add_subdirectory(netcdf)
else()
  add_subdirectory(no_netcdf)
endif()
