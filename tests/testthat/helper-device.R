if (!interactive()) {
  grDevices::pdf(NULL)
  reg.finalizer(environment(), function(e) {
    if (grDevices::dev.cur() > 1L) {
      grDevices::dev.off()
    }
  }, onexit = TRUE)
}
