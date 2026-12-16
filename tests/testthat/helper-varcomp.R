## A small sample does not identify svyplan's between component, and
## svyplan reports it with a classed warning. Tests that draw such samples on
## purpose muffle that class alone.
quiet_unidentified <- function(expr) {
  withCallingHandlers(
    expr,
    svyplan_warning_component_unidentified = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}
