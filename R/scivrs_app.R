#' Launch Shiny App
#'
#' The app runs the analysis code in a study, so it only starts through this function and can only be reached from your own computer. It should never be put on a public server.
#'
#' Create a meta-study file interactively in a shiny app that runs locally in RStudio or your web browser (recommended). It does not connect to the web at all, so your data are completely private.
#'
#' @param study optional study to load
#' @param ... arguments to pass to shiny::runApp
#'
#' @export
#'
#' @returns A study object created or edited by the app
#'
#' @examples
#' \dontrun{ s <- scivrs_app() }
#'
scivrs_app <- function(study = NULL, ...) {
  # check study
  if (!is.null(study) && !"scivrs_study" %in% class(study)) {
    stop("The argument study must be a study object created by scienceverse, or NULL to create it entirely in the app.")
  }

  check_local_host(list(...)$host)

  # check required packages
  pckgs <- c("shiny", "shinydashboard", "shinyjs",
             "shiny.i18n", "DT", "dplyr", "tidyr")
  names(pckgs) <- pckgs
  req_pckgs <- sapply(pckgs, requireNamespace, quietly = TRUE)

  if (all(req_pckgs)) {
    .GlobalEnv$.app.study. <- study
    on.exit(rm(.app.study., envir=.GlobalEnv))

    # # get all local scivrs study objects
    # all <- mget(ls(), envir = globalenv())
    # ss <- lapply(all, class) |> sapply(\(x) "scivrs_study" %in% x)
    # sss <- all[ss]

    opts <- options(scienceverse.local_app = TRUE,
                    shiny.host = "127.0.0.1")
    on.exit(options(opts), add = TRUE)

    shiny::runApp(appDir = system.file("app", package = "scienceverse"), ...)
  } else {
    warning("You need to install the following packages to run the app: ",
            paste(names(req_pckgs[!req_pckgs]), collapse = ", "))
  }
}

#' Check that the app is only reachable from this computer
#'
#' The app runs analysis code, so other computers should never be able to connect to it.
#'
#' @param host the host argument for shiny::runApp, or NULL
#'
#' @return TRUE, or an error
#' @keywords internal
#'
check_local_host <- function(host = NULL) {
  if (!is.null(host) && !isTRUE(host %in% c("127.0.0.1", "localhost"))) {
    stop("The app runs analysis code, so it can only be used on your own computer (host 127.0.0.1).")
  }

  invisible(TRUE)
}
