set (LIB_NAME forces)

# NAG selects the IEEE mode when compiling each test's main program.
add_compile_options("$<$<COMPILE_LANG_AND_ID:Fortran,NAG>:-ieee=full>")

file(COPY files DESTINATION "${CMAKE_CURRENT_BINARY_DIR}")
file(GLOB test_sources LIST_DIRECTORIES false
  RELATIVE "${CMAKE_CURRENT_SOURCE_DIR}" "test_*.[fF]90")

set(excluded_suites)
if(NOT FORCES_WITH_OPTIMIZATION)
  list(APPEND excluded_suites
    test_mo_anneal test_mo_dds test_mo_errormeasures test_mo_mcmc
    test_mo_mcmc_netcdf test_mo_mcmc_no_netcdf test_mo_opt_eval_utils
    test_mo_padds test_mo_sce test_mo_sensitivity)
endif()
if(FORCES_WITH_NETCDF)
  list(APPEND excluded_suites test_mo_mcmc_no_netcdf)
else()
  list(APPEND excluded_suites
    test_mo_grid test_mo_grid_io test_mo_mcmc_netcdf test_mo_netcdf
    test_mo_netcdf_wrapper test_mo_points test_mo_tdigest_restart)
endif()

foreach(source IN LISTS test_sources)
  get_filename_component(testname "${source}" NAME_WE)
  if(testname IN_LIST excluded_suites)
    continue()
  endif()
  add_executable("${testname}" "${source}")
  target_link_libraries("${testname}" PRIVATE ${LIB_NAME})
  add_test(NAME "${testname}" COMMAND "${testname}")
endforeach()

add_executable(check_mo_unittest checks/check_mo_unittest.f90)
target_link_libraries(check_mo_unittest PRIVATE ${LIB_NAME})
add_test(NAME test_mo_unittest
  COMMAND ${CMAKE_COMMAND}
    "-DPROGRAM=$<TARGET_FILE:check_mo_unittest>"
    -P "${CMAKE_CURRENT_SOURCE_DIR}/checks/expect_unittest_cases.cmake")

foreach(suite test_mo_dds test_mo_sce)
  if(TARGET ${suite})
    set_target_properties(${suite} PROPERTIES Fortran_PREPROCESS ON)
    if(FORCES_WITH_MPI)
      target_compile_definitions(${suite} PRIVATE MPI)
    endif()
  endif()
endforeach()

foreach(suite test_mo_tdigest test_mo_tdigest_grid)
  if(FORCES_WITH_OpenMP AND TARGET ${suite})
    target_link_libraries(${suite} PRIVATE project_openmp)
  endif()
endforeach()

if(TARGET test_mo_message OR TARGET test_mo_forces_message OR TARGET test_mo_logging)
  add_library(logging_test_support STATIC checks/logging_test_support.F90)
  set_target_properties(logging_test_support PROPERTIES Fortran_MODULE_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}")
  target_include_directories(logging_test_support INTERFACE "${CMAKE_CURRENT_BINARY_DIR}")
  target_link_libraries(logging_test_support PRIVATE ${LIB_NAME})
  if(FORCES_WITH_MPI)
    target_compile_definitions(logging_test_support PRIVATE MPI)
  endif()

  foreach(suite test_mo_message test_mo_forces_message test_mo_logging)
    if(TARGET ${suite})
      target_link_libraries(${suite} PRIVATE logging_test_support)
    endif()
  endforeach()
endif()

if(TARGET test_mo_logging)
  add_executable(check_logging checks/check_logging.F90)
  target_link_libraries(check_logging PRIVATE ${LIB_NAME})
  if(FORCES_WITH_MPI)
    target_compile_definitions(check_logging PRIVATE MPI)
  endif()
  if(FORCES_WITH_NETCDF)
    target_compile_definitions(check_logging PRIVATE FORCES_WITH_NETCDF)
  endif()
  add_dependencies(test_mo_logging check_logging)

  # case | exit status | required diagnostic | forbidden diagnostic
  set(logging_cases_to_check
    "fatal-plain|1|[forces] sentinel fatal|[FATAL]"
    "fatal-filtered|1|[forces][FATAL] sentinel fatal|[mhm]"
    "warning-fatal|1|[forces][FATAL] sentinel warning|[WARN]"
    "fatal-plain-hidden|1||sentinel hidden"
    "fatal-hidden|1||sentinel hidden"
    "fatal-global-hidden|1||sentinel hidden"
    "fatal-global-visible|1|[forces][FATAL] sentinel visible|[mhm]"
    "warning-global-visible|1|[forces][FATAL] sentinel visible|[mhm]"
    "warning-hidden|1||sentinel hidden"
    "fatal-quiet|1||sentinel quiet"
    "append-shape|1|[forces]|[mhm]"
    "moment-size|1|stddev_dp: n must be at least 2|[mhm]"
    "calendar|1|Unknown selector!|[mhm]"
    "cli-help|0|Plain CLI fixture.|[INFO]"
    "cli-version|0|1.2.3|[INFO]"
    "cli-file|0||Failed to open log file"
    "cli-file-filtered|0||Failed to open log file"
    "cli-file-missing|1|[forces] cli_parser%parse: option expects a nonempty path: log-file|library record"
    "cli-file-empty|1|[forces] cli_parser%parse: option expects a nonempty path: log-file|library record"
    "cli-file-fallback|0|[forces][INFO] library record|[mhm]"
    "scope-default|0|[forces][INFO] library record|[mhm]"
    "scope-bare|0|[forces][INFO] library record|[mhm]"
    "scope-root|0|[INFO] root record|[forces]"
    "scope-forces|0|[forces][INFO] library record|root record")
  if(FORCES_WITH_NETCDF)
    list(APPEND logging_cases_to_check "netcdf-mode|1|Mode argument must be in|[mhm]")
  endif()
  foreach(logging_case IN LISTS logging_cases_to_check)
    string(REPLACE "|" ";" case_parts "${logging_case}")
    list(GET case_parts 0 case_name)
    list(GET case_parts 1 expected_exit)
    list(GET case_parts 2 expected)
    list(GET case_parts 3 forbidden)
    add_test(NAME test_mo_logging_${case_name}
      COMMAND ${CMAKE_COMMAND}
        "-DPROGRAM=$<TARGET_FILE:check_logging>"
        "-DCASE=${case_name}"
        "-DCASE_DIRECTORY=${CMAKE_CURRENT_BINARY_DIR}/logging_case_${case_name}"
        "-DEXPECTED_EXIT=${expected_exit}"
        "-DEXPECTED=${expected}"
        "-DFORBIDDEN=${forbidden}"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/checks/expect_logging_case.cmake")
  endforeach()
endif()

if(TARGET test_mo_tdigest)
  add_executable(error_tdigest errors/error_tdigest.F90)
  target_link_libraries(error_tdigest PRIVATE ${LIB_NAME})
  add_dependencies(test_mo_tdigest error_tdigest)
  set(tdigest_error_cases
    "self_merge|source and destination must differ"
    "merge_overflow|total weight overflow"
    "zero_weight|weight must be positive"
    "nonfinite_weight|weight must be finite"
    "weight_count|values and weights must have the same length"
    "invalid_sample_weight|weight must be positive"
    "query_unprepared|call prepare_queries before evaluating"
    "batch_length|input and output lengths differ")
  if(FORCES_WITH_NETCDF)
    target_compile_definitions(error_tdigest PRIVATE FORCES_WITH_NETCDF)
    list(APPEND tdigest_error_cases
      "centroid_weight|centroid weight must be positive"
      "centroid_nan|centroid values and weights must be finite"
      "inconsistent_weight|inconsistent total weight"
      "endpoint_weights|combined endpoint weight exceeds total"
      "centroid_offsets|offsets must start at zero and be monotone"
      "legacy|unsupported backend or schema"
      "orientation|restart grid orientation differs"
      "mask|digest map mask differs from grid"
      "mask_extra_id|digest map mask differs from grid"
      "packed_order|invalid packed cell order"
      "dimension_order|wrong restart dimension order"
      "packed_offsets|invalid grid packed offsets"
      "write_axes|restart grid coordinates differ")
  endif()
  foreach(error_case IN LISTS tdigest_error_cases)
    string(REPLACE "|" ";" case_parts "${error_case}")
    list(GET case_parts 0 case_name)
    list(GET case_parts 1 expected)
    add_test(NAME test_mo_tdigest_error_${case_name}
      COMMAND ${CMAKE_COMMAND}
        "-DPROGRAM=$<TARGET_FILE:error_tdigest>"
        "-DCASE=${case_name}"
        "-DEXPECTED=${expected}"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/errors/expect_error.cmake")
  endforeach()
endif()

if(TARGET test_mo_csv)
  add_executable(error_csv errors/error_csv.f90)
  target_link_libraries(error_csv PRIVATE ${LIB_NAME})
  add_dependencies(test_mo_csv error_csv)
  add_test(NAME test_mo_csv_fatal
    COMMAND ${CMAKE_COMMAND}
      "-DPROGRAM=$<TARGET_FILE:error_csv>"
      "-DCASE=fatal"
      "-DEXPECTED_EXIT=1"
      "-DEXPECTED=unknown column name"
      -P "${CMAKE_CURRENT_SOURCE_DIR}/checks/expect_logging_case.cmake")
  add_test(NAME test_mo_csv_recover COMMAND error_csv recover)
  set_tests_properties(test_mo_csv_fatal test_mo_csv_recover PROPERTIES WORKING_DIRECTORY "${PROJECT_SOURCE_DIR}")
  set_tests_properties(test_mo_csv_recover PROPERTIES FAIL_REGULAR_EXPRESSION ".")
endif()

if(TARGET test_mo_string)
  add_executable(error_string errors/error_string.f90)
  target_link_libraries(error_string PRIVATE ${LIB_NAME})
  add_dependencies(test_mo_string error_string)
  add_test(NAME test_mo_string_fatal_get
    COMMAND ${CMAKE_COMMAND}
      "-DPROGRAM=$<TARGET_FILE:error_string>"
      "-DCASE=string-fatal-get"
      "-DEXPECTED_EXIT=1"
      "-DEXPECTED=string%get (dp): invalid syntax"
      -P "${CMAKE_CURRENT_SOURCE_DIR}/checks/expect_logging_case.cmake")
  add_test(NAME test_mo_string_recover_get
    COMMAND ${CMAKE_COMMAND}
      "-DPROGRAM=$<TARGET_FILE:error_string>"
      "-DCASE=string-recover-get"
      "-DEXPECTED_EXIT=0"
      "-DEXPECTED="
      "-DFORBIDDEN=[forces]"
      -P "${CMAKE_CURRENT_SOURCE_DIR}/checks/expect_logging_case.cmake")
endif()

if(TARGET test_mo_grid OR TARGET test_mo_grid_scaler)
  add_executable(error_grid_offset errors/error_grid_offset.f90)
  target_link_libraries(error_grid_offset PRIVATE ${LIB_NAME})
  foreach(suite test_mo_grid test_mo_grid_scaler)
    if(TARGET ${suite})
      add_dependencies(${suite} error_grid_offset)
    endif()
  endforeach()
  set(offset_error_cases
    "fractional|check_offset: lower-left displacement must be an integer"
    "offset_range|check_offset: displacement is outside"
    "offset_range_negative|check_offset: displacement is outside"
    "offset_range_large|check_offset: displacement is outside"
    "offset_nonfinite|check_offset: origins, cell size and tolerance must be finite"
    "lost_coverage|active fine cell outside coarse extent"
    "uncovered_mask|fine cells outside of coarse mask"
    "unfilled_mask|coarse cells without any filling fine cells found"
    "fine_padding|derive_fine_grid: fine extent must lie inside"
    "fine_excludes|derive_fine_grid: llcorner excludes required source cells"
    "coarse_empty|derive_coarse_grid: each coarse cell must overlap"
    "coarse_excludes|derive_coarse_grid: llcorner excludes required source cells"
    "origin_fractional|check_offset: lower-left displacement must be an integer"
    "fine_origin_fractional|check_offset: lower-left displacement must be an integer"
    "origin_nonfinite|check_offset: origins, cell size and tolerance must be finite"
    "dims_zero|derive_coarse_grid: derived dimensions are out of range"
    "fine_dims_negative|derive_fine_grid: derived dimensions are out of range"
    "coarse_pad_upper|derive_coarse_grid: each coarse cell must overlap"
    "fine_pad_upper|derive_fine_grid: fine extent must lie inside"
    "coarse_excludes_no_aux|derive_coarse_grid: llcorner excludes required source cells"
    "fine_excludes_no_aux|derive_fine_grid: llcorner excludes required source cells"
    "coarse_dimension_overflow|derive_coarse_grid: derived dimensions are out of range"
    "fine_dimension_overflow|derive_fine_grid: derived dimensions are out of range"
    "mask_origin_fractional|check_offset: lower-left displacement must be an integer"
    "mask_fine_origin_fractional|check_offset: lower-left displacement must be an integer"
    "mask_origin_nonfinite|check_offset: origins, cell size and tolerance must be finite"
    "mask_origin_excludes|grid % mask_extent: origin excludes required source cells"
    "mask_fine_origin_excludes|grid % mask_extent: origin excludes required source cells"
    "mask_empty_excludes|grid % mask_extent: origin excludes required source cells"
    "mask_coarse_dimension_overflow|grid % mask_extent: derived dimensions are out of range"
    "mask_fine_dimension_overflow|grid % mask_extent: derived dimensions are out of range"
    "mask_resolution_ratio|check_factor: Two resolutions"
    "mask_resolution_nonfinite|grid % mask_extent: target resolution must be finite"
    "periodic_up_west|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_up_east|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_up_fill|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_down_west|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_down_east|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_equal_east|scaler: active target cells cross the periodic source longitude boundary"
    "periodic_global_up|scaler: periodic grids must use the same longitude interval"
    "periodic_global_down|scaler: periodic grids must use the same longitude interval"
    "periodic_global_equal|scaler: periodic grids must use the same longitude interval"
    "periodic_coarse_west|derive_coarse_grid: longitude extent exceeds periodic source"
    "periodic_coarse_east|derive_coarse_grid: longitude extent exceeds periodic source"
    "periodic_coarse_empty|derive_coarse_grid: longitude extent exceeds periodic source"
    "periodic_coarse_default|derive_coarse_grid: longitude extent exceeds periodic source"
    "periodic_mask_padding|derive_coarse_grid: longitude extent exceeds periodic source"
    "periodic_fine_west|derive_fine_grid: longitude extent exceeds periodic source"
    "periodic_fine_east|derive_fine_grid: longitude extent exceeds periodic source"
    "periodic_fine_default|derive_fine_grid: longitude extent exceeds periodic source"
    "no_overlap|active coarse cell outside fine extent"
    "coordinate_system|grids don't use the same coordinate system"
    "resolution_ratio|check_factor: Two resolutions"
    "equal_mask|coarse cells without any filling fine cells found"
    "equal_fill_geometry|active coarse cell outside fine extent"
    "equal_no_donor|no valid target result is available to fill missing cells"
    "equal_real_fraction|class fraction upscaling operator not supported for real input data"
    "equal_integer_fraction|class fraction upscaling operator not supported for integer output data"
    "fill_geometry|active fine cell outside coarse extent")
  foreach(error_case IN LISTS offset_error_cases)
    string(REPLACE "|" ";" case_parts "${error_case}")
    list(GET case_parts 0 case_name)
    list(GET case_parts 1 expected)
    add_test(NAME test_mo_grid_offset_${case_name}
      COMMAND ${CMAKE_COMMAND}
        "-DPROGRAM=$<TARGET_FILE:error_grid_offset>"
        "-DCASE=${case_name}"
        "-DEXPECTED=${expected}"
        -P "${CMAKE_CURRENT_SOURCE_DIR}/errors/expect_error.cmake")
  endforeach()
endif()
