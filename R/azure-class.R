#' @docType class
#' @title Azure platform class
#' @description This class represents the Azure platform.
#' @name azure-class
#'
#' @importClassesFrom AnVILBase Platform
#' @importFrom methods new
#' @importFrom AnVILBase cloud_platform
#'
#' @returns An object of class `azure`.
#'
#' @examples
#' showClass("azure")
#'
#' @exportClass azure
.azure <- setClass("azure", contains = "Platform")

#' @rdname azure-class
#'
#' @examples
#' az <- azure()
#' az
#' showClass(class(az))
#' @export
azure <- function() {
    .azure()
}

#' @rdname azure-class
#'
#' @param object An object of class `azure`.
#'
#' @importFrom methods show
#' @exportMethod show
setMethod("show", signature = c(object = "azure"), definition =
    function(object) {
        cat(
            "class: ", class(object), "\n",
            "platform: AnVIL on Azure\n",
            sep = ""
        )
        invisible(NULL)
    }
)
