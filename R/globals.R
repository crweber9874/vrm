utils::globalVariables(".vrm_w")

# Lets deprecated wrappers call other deprecated functions without warning twice.
.quiet_deprecated <- function(expr) {
  withCallingHandlers(expr, deprecatedWarning = function(w) invokeRestart("muffleWarning"))
}
