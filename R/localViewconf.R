#' Default local viewconf
#'
#' Returns a minimal but complete viewconf as an R list.  Pass this to
#' \code{coolviewer()} or modify it to point at your own tilesets.
#' @param localhost the hostname.
#' @param port the port number.
default_local_viewconf <- function(localhost="http://127.0.0.1", port=3838) {
    localhost <- paste(localhost, port, sep=':')
    default_router <- .globals$api_path
    full_router <- paste0(localhost, default_router)
    list0L <- setNames(list(), character(0))
    list(
        editable  = TRUE,
        viewEditable = TRUE,
        tracksEditable = FALSE,
        hideHeader = FALSE,
        zoomFixed = FALSE,
        trackSourceServers = list(full_router, "https://higlass.io/api/v1"),
        exportViewUrl      = paste0(default_router, "/viewconfs"),
        views = list(
            list(
                uid = "main-view",
                initialXDomain = list(0, 2000000000),
                initialYDomain = list(0, 2000000000),
                genomePositionSearchBox = list(
                    autocompleteServer = full_router,
                    autocompleteId     = "autocompleteId",
                    chromInfoServer    = full_router,
                    visible            = FALSE
                ),
                layout = list(x = 0, y = 0, w = 12, h = 12,
                              moved = FALSE, static = FALSE),
                tracks = list(
                    top = list(
                        list(
                            uid    = "top-axis",
                            type   = "top-axis",
                            height = 20L,
                            options = list(
                                name = 'top coordinates',
                                tickPositions      = "even",
                                tickFormat         = "si",
                                showMousePosition  = TRUE,
                                mousePositionColor = "#999999"
                            )
                        )
                    ),
                    left = list(
                        list(
                            uid   = "left-axis",
                            type  = "left-axis",
                            width = 80L,
                            options = list(
                                name = 'left-axis1',
                                tickPositions      = "even",
                                tickFormat         = "si",
                                showMousePosition  = TRUE,
                                mousePositionColor = "#999999"
                            )
                        )
                    ),
                    center = list(
                        list(
                            uid  = "hic-heatmap",
                            type = "combined",
                            contents = list(
                                list(
                                    uid = "hic-heatmap-inner",
                                    type = "heatmap",
                                    server = full_router, # same origin
                                    tilesetUid = "synthetic-hic-uuid-0001",
                                    options = list(
                                        name = "Synthetic Hi-C",
                                        colorRange = 
                                            list("white",
                                                 "rgba(245,166,35,1.0)",
                                                 "rgba(208,2,27,1.0)",
                                                 "black"),
                                        heatmapValueScaling = "log",
                                        valueScaleMin = 0.0001,
                                        valueScaleMax = 10,
                                        showMousePosition = TRUE,
                                        mousePositionColor = "#999999",
                                        labelPosition = "topLeft",
                                        labelColor = "black",
                                        labelBackgroundColor = "white",
                                        labelBackgroundOpacity = 0.5,
                                        showTooltip = TRUE,
                                        totalLength = 2000000000
                                    )
                                )
                            )
                        )
                    ),
                    right  = list(),
                    bottom = list()
                )
            )
        ),
        zoomLocks      = list(locksByViewUid = list0L, locksDict = list0L),
        locationLocks  = list(locksByViewUid = list0L, locksDict = list0L),
        valueScaleLocks = list(locksByViewUid = list0L, locksDict = list0L)
    )
}

create_local_viewconf <- function(session, uid, viewname){
    hostname <- session$clientData$url_hostname
    port <- session$clientData$url_port
    protocol <- session$clientData$url_protocol
    localhost <- paste0(protocol, '//', hostname)
    localserver <- paste0(localhost, ':', port, .globals$api_path)
    chromInfoPath <- paste0(localserver, '/chrom-sizes/?id=', uid)
    viewconf <- default_local_viewconf(localhost=localhost, port=port)
    viewconf$views[[1]]$uid <- viewname
    viewconf$views[[1]]$chromInfoPath <- chromInfoPath
    viewconf$views[[1]]$genomePositionSearchBox$chromInfoId <- uid
    viewconf$views[[1]]$genomePositionSearchBox$autocompleteId <-
        sub('.{10}$', 'chromlabel', uid)
    viewconf$views[[1]]$autocompleteSource <-
        paste0(localserver, '/suggest/?d=',
               viewconf$views[[1]]$genomePositionSearchBox$autocompleteId,
               '&')
    viewconf$views[[1]]$tracks$center[[1]]$contents[[1]]$tilesetUid <- uid
    viewconf$views[[1]]$tracks$center[[1]]$contents[[1]]$options$name <-
        'localfile'
    len_info <- fetch_cooler_lengthinfo(uid)
    totalLength <- len_info$totalLength
    viewconf$views[[1]]$tracks$center[[1]]$contents[[1]]$options$totalLength <-
        len_info$totalLength
    viewconf$views[[1]]$initialXDomain <- list(0, totalLength)
    viewconf$views[[1]]$initialYDomain <- list(0, totalLength)
    viewconf$views[[1]]$tracks$center[[1]]$contents[[1]]$options$maxWidth <-
        len_info$maxWidth
    anno_uid <- convert_mcoolUID_to_annoUID(uid)
    loop_uid <- convert_mcoolUID_to_loopUID(uid)
    viewconf$views[[1]]$tracks$top <- list(
        list(
            chromInfoPath    = chromInfoPath,
            type   = "horizontal-chromosome-labels",
            height = 30L,
            uid = sub('.{11}$', 'chromlabelh', uid),
            server = localserver,
            tilesetUid = uid,
            options = list(
                tickPositions      = "even",
                tickFormat         = "si",
                showMousePosition  = TRUE,
                mousePositionColor = "#999999"
            )
        )
    )
    # viewconf$views[[1]]$tracks$left <- list(
    #     list(
    #         chromInfoPath    = chromInfoPath,
    #         type   = "vertical-chromosome-labels",
    #         height = 30L,
    #         uid = sub('.{11}$', 'chromlabelv', uid),
    #         server = localserver,
    #         tilesetUid = uid,
    #         options = list(
    #             tickPositions      = "even",
    #             tickFormat         = "si",
    #             showMousePosition  = TRUE,
    #             mousePositionColor = "#999999"
    #         )
    #     )
    # )
    viewconf$views[[1]]$tracks$left <- list()
    viewconf$views[[1]]$tracks$bottom <- list(
        list(
            uid = anno_uid,
            type = "horizontal-gene-annotations",
            tilesetUid = anno_uid,
            server = localserver,
            height = 60L,
            options = list(
                name = "Gene Annotations",
                fontSize = 10,
                labelColor = "black",
                labelBackgroundColor = "#ffffff",
                labelPosition = "hidden",
                labelLeftMargin = 0,
                labelRightMargin = 0,
                labelTopMargin = 0,
                labelBottomMargin = 0,
                minHeight = 24,
                plusStrandColor = "blue",
                minusStrandColor = "red",
                trackBorderWidth = 0,
                trackBorderColor = "black",
                showMousePosition = TRUE,
                mousePositionColor = "#000000",
                geneAnnotationHeight = 16,
                geneLabelPosition = "outside",
                geneStrandSpacing = 4
            )
        ),
        list(
            type = "combined",
            height = 80L,
            contents = list(
                list(
                    filetype = "cooler",
                    server = localserver,
                    tilesetUid = uid,
                    type = "horizontal-heatmap",
                    options = list(
                        labelPosition = "bottomRight",
                        fontSize = 6,
                        colorRange = list("white",
                                          "rgba(245,166,35,1.0)",
                                          "rgba(208,2,27,1.0)",
                                          "black"),
                        heatmapValueScaling = "log",
                        valueScaleMin = 0.0001,
                        valueScaleMax = 10,
                        backgroundColor = "#eeeeee",
                        labelLeftMargin = 0,
                        labelRightMargin = 0,
                        labelTopMargin = 0,
                        labelBottomMargin = 0,
                        labelShowResolution = TRUE,
                        labelShowAssembly = TRUE,
                        labelColor = "black",
                        showMousePosition = TRUE,
                        minWidth = 100,
                        minHeight = 40,
                        trackBorderWidth = 0,
                        trackBorderColor = "black"
                    )
                ),
                list(
                    uid = loop_uid,
                    tilesetUid = loop_uid,
                    server = localserver,
                    type = "horizontal-2d-rectangle-domains",
                    options = list(
                        rectangleDomainOpacity = 0.6,
                        trackBorderWidth = 2,
                        labelPosition = "hidden",
                        labelColor = "black",
                        rectangleDomainFillColor = "grey",
                        labelTextOpacity = 0.2,
                        trackBorderColor = "white",
                        rectangleDomainStrokeColor = "black",
                        labelLeftMargin = 0,
                        labelRightMargin = 0,
                        labelTopMargin = 0,
                        labelBottomMargin = 0,
                        minSquareSize = "none",
                        showTooltip = TRUE
                    )
                )
            )
        )
    )
    return(viewconf)
}
