# case | exit status | required diagnostic | forbidden diagnostic
set(logging_cases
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
  list(APPEND logging_cases "netcdf-mode|1|Mode argument must be in|[mhm]")
endif()
