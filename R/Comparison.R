#' @importFrom antitrust compare comparison_data
#' @export compare
NULL

.role_comparison <- function(object, request) {
    if (!class(object)[1L] %in% c("StackelbergLogit", "StackelbergCES",
                                  "CoreFringeLogit", "CoreFringeCES"))
        stop("Unsupported coordination result")
    antitrust::comparison_bertrand(object, request)
}
#' @export
setMethod("comparison_data", "StackelbergLogit", .role_comparison)
#' @export
setMethod("comparison_data", "StackelbergCES", .role_comparison)
#' @export
setMethod("comparison_data", "CoreFringeLogit", .role_comparison)
#' @export
setMethod("comparison_data", "CoreFringeCES", .role_comparison)
