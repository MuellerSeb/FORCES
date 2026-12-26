add_executable(check_mo_unittest check_mo_unittest.f90)
target_link_libraries(check_mo_unittest PRIVATE forces)
add_test(NAME check_mo_unittest
  COMMAND ${CMAKE_COMMAND}
    "-DPROGRAM=$<TARGET_FILE:check_mo_unittest>"
    -P "${CMAKE_CURRENT_SOURCE_DIR}/expect_unittest_cases.cmake")

add_executable(check_mo_logging check_mo_logging.F90)
target_link_libraries(check_mo_logging PRIVATE forces)
if(FORCES_WITH_MPI)
  target_compile_definitions(check_mo_logging PRIVATE MPI)
endif()
if(FORCES_WITH_NETCDF)
  target_compile_definitions(check_mo_logging PRIVATE FORCES_WITH_NETCDF)
endif()

include("${CMAKE_CURRENT_SOURCE_DIR}/check_mo_logging_cases.cmake")
add_test(NAME check_mo_logging
  COMMAND ${CMAKE_COMMAND}
    "-DPROGRAM=$<TARGET_FILE:check_mo_logging>"
    "-DCASES=${logging_cases}"
    "-DCASE_ROOT=${CMAKE_CURRENT_BINARY_DIR}"
    -P "${CMAKE_CURRENT_SOURCE_DIR}/expect_logging_case.cmake")
