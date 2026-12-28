# A failing process alone is insufficient: verify the intended diagnostic too.
function(check_error program case_name expected)
  execute_process(
    COMMAND "${program}" "${case_name}"
    RESULT_VARIABLE result
    OUTPUT_VARIABLE output
    ERROR_VARIABLE error)
  if(NOT "${result}" STREQUAL "1")
    message(SEND_ERROR "${case_name}: expected exit code 1, got ${result}\n${output}${error}")
    return()
  endif()
  string(FIND "${output}${error}" "${expected}" diagnostic_position)
  if(diagnostic_position EQUAL -1)
    message(SEND_ERROR "${case_name}: missing diagnostic '${expected}'\n${output}${error}")
    return()
  endif()
  # Multiple reports can indicate concurrent fatal errors from OpenMP workers.
  string(LENGTH "${expected}" diagnostic_length)
  math(EXPR diagnostic_end "${diagnostic_position} + ${diagnostic_length}")
  string(SUBSTRING "${output}${error}" ${diagnostic_end} -1 remaining_output)
  string(FIND "${remaining_output}" "${expected}" duplicate_position)
  if(NOT duplicate_position EQUAL -1)
    message(SEND_ERROR "${case_name}: diagnostic reported more than once\n${output}${error}")
  endif()
endfunction()

if(NOT CASES)
  message(FATAL_ERROR "No error cases were provided")
endif()
# Each case must run in its own process because the expected error terminates it.
foreach(error_case IN LISTS CASES)
  string(REPLACE "|" ";" case_parts "${error_case}")
  list(GET case_parts 0 case_name)
  list(GET case_parts 1 expected)
  check_error("${PROGRAM}" "${case_name}" "${expected}")
endforeach()
