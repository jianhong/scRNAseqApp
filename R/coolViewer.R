#' Browse cool files
#' @param viewconf A named list following the HiGlass viewconf schema.
#'   Defaults to a bundled example showing GM12878 Hi-C at chr14:50–90 Mb (hg19).
#' @param width,height Widget dimensions (CSS units or pixels).
#' @param elementId Optional explicit HTML element id.
#' @return An object of class htmlwidget
#' @importFrom htmlwidgets createWidget shinyWidgetOutput shinyRenderWidget
#' @importFrom methods getPackageName
coolViewer <- function(viewconf = default_viewconf(),
                       width="100%", height=600,
                       elementId = NULL){
    createWidget(
        name = 'coolviewer',
        x = list(viewconf=viewconf),
        width = width,
        height = height,
        package = getPackageName(),
        elementId = elementId
    )
}

# Default viewconf nothing in here
default_viewconf <- function() {
    list(
        editable  = TRUE,
        viewEditable = TRUE,
        tracksEditable = TRUE,
        hideHeader = FALSE,
        zoomFixed = FALSE,
        trackSourceServers = list("https://higlass.io/api/v1"),
        exportViewUrl      = "https://higlass.io/api/v1/viewconfs",
        views = list(),
        zoomLocks      = list(locksByViewUid = list(), locksDict = list()),
        locationLocks  = list(locksByViewUid = list(), locksDict = list()),
        valueScaleLocks = list(locksByViewUid = list(), locksDict = list())
    )
}

#' Shiny bindings for coolViewer
#'
#' Output and render functions for using coolViewer within Shiny
#' applications and interactive Rmd documents.
#'
#' @param outputId output variable to read from
#' @param width,height Must be a valid CSS unit (like \code{'100\%'},
#'   \code{'400px'}, \code{'auto'}) or a number, which will be coerced to a
#'   string and have \code{'px'} appended.
#' @param expr An expression that generates a coolViewer
#' @param env The environment in which to evaluate \code{expr}.
#' @param quoted Is \code{expr} a quoted expression (with \code{quote()})? This
#'   is useful if you want to save an expression in a variable.
#'
#' @name coolViewer-shiny
#' @importFrom htmlwidgets shinyWidgetOutput shinyRenderWidget
coolViewerOutput <- function(outputId, width = '100%', height = '600px'){
    shinyWidgetOutput(outputId, 'coolviewer', width, height,
                      package = getPackageName())
}

#' @rdname coolViewer-shiny
rendercoolViewer <- function(expr, env = parent.frame(), quoted = FALSE) {
    if (!quoted) { expr <- substitute(expr) } # force quoted
    shinyRenderWidget(expr, coolViewerOutput, env, quoted = TRUE)
}

