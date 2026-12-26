execute_process(COMMAND "${PROGRAM}" pass
  RESULT_VARIABLE result OUTPUT_VARIABLE output ERROR_VARIABLE error)
if(NOT result STREQUAL "0" OR NOT output STREQUAL "" OR NOT error STREQUAL "")
  message(FATAL_ERROR "Passing suite should exit zero with no output. Got ${result}\n${output}${error}")
endif()

execute_process(COMMAND "${PROGRAM}" fail
  RESULT_VARIABLE result OUTPUT_VARIABLE output ERROR_VARIABLE error)
if(NOT result STREQUAL "1" OR NOT output STREQUAL "")
  message(FATAL_ERROR "Failing suite should exit 1 and report on stderr. Got ${result}\n${output}${error}")
endif()

foreach(expected IN ITEMS
    "FAIL shape mismatches / Integer shape mismatch"
    "expected shape [1], actual shape [2]"
    "FAIL shape mismatches / Real shape mismatch"
    "expected shape [2], actual shape [1]"
    "FAIL shape mismatches / Integer rank mismatch"
    "expected shape [1, 2], actual shape [2]"
    "FAIL shape mismatches / Real extent mismatch"
    "expected shape [1, 2], actual shape [2, 1]"
    "FAIL shape mismatches / Integer scalar actual"
    "expected shape [1], actual shape []"
    "FAIL shape mismatches / Real scalar actual"
    "expected shape [0], actual shape []"
    "FAIL value mismatches / I1 scalar mismatch"
    "expected -7, actual -8"
    "FAIL value mismatches / I2 vector mismatch"
    "index 2, expected 256, actual 257"
    "FAIL value mismatches / Integer vector mismatch"
    "index 2, expected 2, actual 9"
    "FAIL value mismatches / I8 vector mismatch"
    "index 2, expected 9007199254740992, actual 9007199254740993"
    "FAIL value mismatches / Logical vector mismatch"
    "index 2, expected false, actual true"
    "FAIL value mismatches / SP exact mismatch"
    "index 2, expected 1.00000000E+00, actual 2.00000000E+00"
    "FAIL value mismatches / DP exact mismatch"
    "expected 1.0000000000000000E+000, actual 1.0000000000000002E+000"
    "FAIL value mismatches / SP vector mismatch"
    "index 2, expected 2.00000000E+00, actual 2.25000000E+00"
    "FAIL value mismatches / Real vector mismatch"
    "index 2, expected 2.0000000000000000E+000, actual 2.2500000000000000E+000"
    "difference 2.5000000000000000E-001, absolute tolerance 1.2500000000000000E-001"
    "FAIL value mismatches / Integer matrix mismatch"
    "index (2, 1), expected 0, actual 9"
    "FAIL value mismatches / Real matrix mismatch"
    "index (1, 2), expected 0.0000000000000000E+000, actual 2.0000000000000000E+000"
    "FAIL value mismatches / Character mismatch"
    "expected \"reach\", actual \"river \""
    "FAIL logical assertions / False condition"
    "expected false, actual true"
    "FAIL logical assertions / All mask"
    "index (1, 2), expected true, actual false"
    "FAIL logical assertions / None mask"
    "index 1, expected false, actual true"
    "FAIL logical assertions / Any mask"
    "expected at least one true element, 0 of 2 elements are true"
    "FAIL logical assertions / Any empty mask"
    "expected at least one true element, 0 of 0 elements are true"
    "FAIL invalid comparisons / NaN exact mismatch"
    "FAIL invalid comparisons / NaN reference"
    "difference unavailable for nonfinite operands"
    "FAIL invalid comparisons / Negative tolerance"
    "FAIL invalid comparisons / NaN tolerance"
    "invalid absolute tolerance"
    "FAIL invalid comparisons / SP unrepresentable difference"
    "FAIL invalid comparisons / Unrepresentable difference"
    "difference exceeds representable range"
    "FAIL comparison failures / Strict lower bound"
    "expected > 5, actual 5"
    "FAIL comparison failures / Inclusive lower bound"
    "expected >= 1.0000000000000000E+000, actual 5.0000000000000000E-001"
    "FAIL comparison failures / Strict upper bound"
    "expected < 1.00000000E+00, actual 1.00000000E+00"
    "FAIL comparison failures / Inclusive upper bound"
    "expected <= 9007199254740992, actual 9007199254740993"
    "FAIL comparison failures / NaN bound"
    "FAIL comparison failures / NaN actual"
    "FAIL comparison failures / Scalar bound for vector\n  index 2, expected > 2, actual 2"
    "FAIL comparison failures / Elementwise matrix bound\n  index (2, 1), expected <= 6, actual 8"
    "FAIL comparison failures / NaN in vector\n  index 2, expected <= 2.00000000E+00, actual "
    "FAIL comparison failures / Array bound for scalar\n  expected shape [1], actual shape []"
    "FAIL comparison failures / Ordered comparison rank mismatch\n  expected shape [1, 2], actual shape [2]"
    "FAIL comparison failures / Ordered comparison extent mismatch\n  expected shape [1, 2], actual shape [2, 1]"
    "FAIL precondition / Unmet precondition"
    "expected true, actual false"
    "6 of 7 cases failed (42 failed assertions)")
  string(FIND "${error}" "${expected}" position)
  if(position EQUAL -1)
    message(FATAL_ERROR "Missing '${expected}' on stderr\n${error}")
  endif()
endforeach()

if(error MATCHES "Unexpected dependent check|index 3|FAIL passing checks")
  message(FATAL_ERROR "Unexpected assertion failure\n${error}")
endif()

execute_process(COMMAND "${PROGRAM}" fixtures
  RESULT_VARIABLE result OUTPUT_VARIABLE output ERROR_VARIABLE error)
if(NOT result STREQUAL "1" OR NOT output STREQUAL "")
  message(FATAL_ERROR "Fixture failures should exit 1 and report on stderr. Got ${result}\n${output}${error}")
endif()

set(previous_position -1)
foreach(expected IN ITEMS
    "FAIL fixture setup / Setup fixture failure"
    "FAIL fixture setup / Teardown fixture failure"
    "FAIL fixture early return / Unmet precondition"
    "FAIL fixture early return / Teardown fixture failure"
    "FAIL fixture teardown / Teardown fixture failure"
    "3 of 4 cases failed (5 failed assertions)")
  string(FIND "${error}" "${expected}" position)
  if(position LESS_EQUAL previous_position)
    message(FATAL_ERROR "Missing or out-of-order '${expected}' on stderr\n${error}")
  endif()
  set(previous_position ${position})
endforeach()

if(error MATCHES "fixture setup / Unmet precondition|FAIL fixture cleared|Unexpected dependent check")
  message(FATAL_ERROR "Unexpected fixture assertion failure\n${error}")
endif()
