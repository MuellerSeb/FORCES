# NAG selects the IEEE mode when compiling each test's main program.
add_compile_options("$<$<COMPILE_LANG_AND_ID:Fortran,NAG>:-ieee=full>")

# Use one working directory in the build tree so files/... resolves for every suite.
set(forces_test_working_directory "${CMAKE_CURRENT_BINARY_DIR}")
file(COPY files DESTINATION "${forces_test_working_directory}")

# Each standalone executable runs a full suite and uses its source basename in CTest.
function(add_forces_unittest source)
  get_filename_component(testname "${source}" NAME_WE)
  add_executable("${testname}" "${source}")
  target_link_libraries("${testname}" PRIVATE forces)
  # Enable directives in test sources even when forces keeps OpenMP private.
  if(FORCES_WITH_OpenMP)
    target_link_libraries("${testname}" PRIVATE project_openmp)
  endif()
  # The forces target supplies MPI linkage. The macro selects MPI code in .F90 suites.
  if(FORCES_WITH_MPI)
    target_compile_definitions("${testname}" PRIVATE MPI)
  endif()
  add_test(NAME "${testname}" COMMAND "${testname}"
    WORKING_DIRECTORY "${forces_test_working_directory}")
endfunction()

# Discover suites in the caller's directory only. Reconfigure after adding a suite.
function(add_forces_unittests)
  file(GLOB test_sources LIST_DIRECTORIES false
    RELATIVE "${CMAKE_CURRENT_SOURCE_DIR}" "test_*.[fF]90")
  foreach(source IN LISTS test_sources)
    add_forces_unittest("${source}")
  endforeach()
endfunction()

# Core suites run even when optimization and NetCDF are disabled.
add_subdirectory(test_core)

# Enable whole directories when their required library features are available.
if(FORCES_WITH_OPTIMIZATION)
  add_subdirectory(test_optimization)
endif()
if(FORCES_WITH_NETCDF)
  add_subdirectory(test_netcdf)
endif()

# Register subprocess checks and error cases with their own expectations.
add_subdirectory(checks)
add_subdirectory(errors)
