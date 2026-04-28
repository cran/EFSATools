.onAttach <- function(...) {
  attached_ <- .efsaToolsAttach()
  .informStartup(.efsaToolsAttachMessage(attached_))
}
