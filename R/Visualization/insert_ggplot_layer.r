# Source - https://stackoverflow.com/a/20250185
# Posted by Ricardo Saporta, modified by community. See post 'Timeline' for change history
# Retrieved 2026-02-20, License - CC BY-SA 3.0

insert_ggplot_layer <- function(p, after = 0, ...) {
  #  p     : Plot object
  # after  : Position where to insert new layers, relative to existing layers
  #  ...   : additional layers, separated by commas (,) instead of plus sign (+)

  if (after < 0) {
    after <- after + length(p$layers)
  }

  if (!length(p$layers)) {
    p$layers <- list(...)
  } else {
    p$layers <- append(p$layers, list(...), after)
  }

  return(p)
}
