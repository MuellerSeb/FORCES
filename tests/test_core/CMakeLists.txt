add_forces_unittests()

# Share logger setup and teardown across the message and logging suites.
add_library(logging_test_support STATIC logging_test_support.F90)
set_target_properties(logging_test_support PROPERTIES Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}")
target_include_directories(logging_test_support INTERFACE "${CMAKE_CURRENT_BINARY_DIR}")
target_link_libraries(logging_test_support PRIVATE forces)
if(FORCES_WITH_MPI)
  target_compile_definitions(logging_test_support PRIVATE MPI)
endif()

foreach(suite test_mo_message test_mo_forces_message test_mo_logging)
  target_link_libraries(${suite} PRIVATE logging_test_support)
endforeach()
