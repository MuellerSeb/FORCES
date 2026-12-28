# Build a driver and register its fatal cases. An optional second argument names the CTest entry.
function(add_forces_error_test source)
  get_filename_component(driver "${source}" NAME_WE)
  set(testname "${driver}")
  if(ARGC GREATER 1)
    set(testname "${ARGV1}")
  endif()
  add_executable("${driver}" "${source}")
  target_link_libraries("${driver}" PRIVATE forces)
  if(FORCES_WITH_NETCDF)
    target_compile_definitions("${driver}" PRIVATE FORCES_WITH_NETCDF)
  endif()
  include("${CMAKE_CURRENT_SOURCE_DIR}/${driver}_cases.cmake")
  add_test(NAME "${testname}"
    COMMAND ${CMAKE_COMMAND}
      "-DPROGRAM=$<TARGET_FILE:${driver}>"
      "-DCASES=${error_cases}"
      -P "${CMAKE_CURRENT_SOURCE_DIR}/expect_error.cmake")
endfunction()

add_forces_error_test(error_mo_tdigest.F90)

add_forces_error_test(error_mo_csv.f90 error_mo_csv_fatal)
add_test(NAME error_mo_csv_recover COMMAND error_mo_csv recover)
set_tests_properties(error_mo_csv_fatal error_mo_csv_recover PROPERTIES WORKING_DIRECTORY "${PROJECT_SOURCE_DIR}")
set_tests_properties(error_mo_csv_recover PROPERTIES FAIL_REGULAR_EXPRESSION ".")

add_forces_error_test(error_mo_string.f90 error_mo_string_fatal_get)
add_test(NAME error_mo_string_recover_get COMMAND error_mo_string string-recover-get)
set_tests_properties(error_mo_string_recover_get PROPERTIES FAIL_REGULAR_EXPRESSION "\\[forces\\]")

add_forces_error_test(error_mo_grid_offset.f90)
