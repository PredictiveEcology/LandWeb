## Upload to Google Drive for the upload targets (R/targets_upload.R), by
## workflowtools::drive_sync(): a one-way sync that lists each destination folder once, skips a file
## whose name and md5 match the one file of that name on Drive, updates a changed file in place (so
## its Drive id and links stay the same), uploads a new one, and creates a missing folder. Nothing
## on Drive is ever deleted.
##
## LandWeb's part is the login: the service-account key named by GOOGLEDRIVE_AUTH (which .Rprofile
## sets from LandWeb.Renviron), and a check that Drive reports a service account, so a pipeline run
## never uploads under a person's login.

#' Sync local files to a Drive folder as the LandWeb service account
#'
#' @param ... Passed to [workflowtools::drive_sync()]: `files`, `root`, `folder`, `path`, `dry_run`,
#'   `create_folders`, `workers`.
#' @param key Path to the service-account key; by default `GOOGLEDRIVE_AUTH`.
#' @param api Drive functions; by default [workflowtools::drive_api()] logged in with `key`. The
#'   tests pass a fake Drive.
#'
#' @return The plan from [workflowtools::drive_sync()]: one row per folder and file, with its
#'   action, md5 and Drive id.
landweb_drive_sync <- function(..., key = Sys.getenv("GOOGLEDRIVE_AUTH"), api = NULL) {
  if (is.null(api)) {
    if (!nzchar(key)) {
      stop(
        "landweb_drive_sync(): GOOGLEDRIVE_AUTH is not set, so there is no service-account key ",
        "to log in with (LandWeb.Renviron, see .Rprofile)",
        call. = FALSE
      )
    }
    api <- workflowtools::drive_api(key = key)
  }
  workflowtools::drive_sync(
    ...,
    api = api,
    account_pattern = "[.]iam[.]gserviceaccount[.]com$"
  )
}
