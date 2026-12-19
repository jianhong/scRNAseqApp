#' Default local viewconf
#'
#' Returns a minimal but complete viewconf as an R list.  Pass this to
#' \code{coolviewer()} or modify it to point at your own tilesets.
#' @param uid The uid of the mcools
#' @param viewname the viewnames.
#' @param showbottom add bottom track or not.
#' @param localhost the hostname.
#' @param port the port number.
default_local_viewconf <- function(uid, viewname, showbottom=TRUE,
                                  localhost="http://127.0.0.1", port=3838) {
    localhost <- paste(localhost, port, sep=':')
    default_router <- .globals$api_path
    
    localserver <- paste0(localhost, default_router)
    chromInfoPath <- paste0(localserver, '/chrom-sizes/?id=', uid[1])
    list0L <- setNames(list(), character(0))
    wid <- max(floor(12/length(uid)), 3)
    bottom <- list()
    views <- mapply(uid, viewname, seq_along(uid), FUN=function(uuid, vn, ix){
        path <- get_interaction_pathname(uuid)
        len_info <- fetch_cooler_lengthinfo(uuid)
        totalLength <- len_info$totalLength
        autocompleteId <- sub('.{10}$', 'chromlabel', uuid)
        anno_uid <- convert_mcoolUID_to_annoUID(uuid)
        loop_uid <- convert_mcoolUID_to_loopUID(uuid)
        bottom <- list()
        if(showbottom){
            bottom <- list(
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
                            tilesetUid = uuid,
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
        }
        left <- list()
        list(
            uid = vn,
            chromInfoPath = chromInfoPath,
            initialXDomain = list(0, totalLength),
            initialYDomain = list(0, totalLength),
            genomePositionSearchBox = list(
                autocompleteServer = localserver,
                autocompleteId = autocompleteId,
                chromInfoServer = localserver,
                chromInfoId = uuid,
                visible = FALSE
            ),
            autocompleteSource =
                paste0(localserver, '/suggest/?d=', autocompleteId, '&'),
            layout = list(x = (ix-1)*wid, y = 0, w = wid, h = 12,
                          moved = FALSE, static = FALSE),
            tracks = list(
                top = list(
                    list(
                        chromInfoPath = chromInfoPath,
                        type = "horizontal-chromosome-labels",
                        height = 30L,
                        uid = sub('.{11}$', 'chromlabelh', uuid),
                        server = localserver,
                        tilesetUid = uuid,
                        options = list(
                            tickPositions = "even",
                            tickFormat = "si",
                            showMousePosition = TRUE,
                            mousePositionColor = "#999999"
                        )
                    )
                ),
                left = left,
                center = list(
                    list(
                        uid  = "hic-heatmap",
                        type = "combined",
                        contents = list(
                            list(
                                uid = "hic-heatmap-inner",
                                type = "heatmap",
                                server = localserver, # same origin
                                tilesetUid = uuid,
                                options = list(
                                    name = sub('.mcool', '', basename(path[2])),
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
                                    totalLength = len_info$totalLength,
                                    maxWidth = len_info$maxWidth
                                )
                            )
                        )
                    )
                ),
                right  = list(),
                bottom = bottom
            )
        )
    }, SIMPLIFY = FALSE)
    views <- unname(views)
    zoomLocks <- getLocationOrZoomLocks(views, location = FALSE)
    locationLocks <- getLocationOrZoomLocks(views, location = TRUE)
    list(
        editable  = TRUE,
        viewEditable = TRUE,
        tracksEditable = FALSE,
        hideHeader = !showbottom,
        zoomFixed = FALSE,
        trackSourceServers = list(localserver, "https://higlass.io/api/v1"),
        exportViewUrl      = paste0(default_router, "/viewconfs"),
        views = views,
        zoomLocks      = zoomLocks,
        locationLocks  = locationLocks,
        valueScaleLocks = list(locksByViewUid = list0L, locksDict = list0L)
    )
}

create_local_viewconf <- function(session, uid, viewname, showbottom=TRUE){
    hostname <- session$clientData$url_hostname
    port <- session$clientData$url_port
    protocol <- session$clientData$url_protocol
    localhost <- paste0(protocol, '//', hostname)
    localserver <- paste0(localhost, ':', port, .globals$api_path)
    chromInfoPath <- paste0(localserver, '/chrom-sizes/?id=', uid)
    viewconf <- default_local_viewconf(
        uid, viewname, showbottom=showbottom, localhost=localhost, port=port)
    return(viewconf)
}

getViewsName <- function(views){
    vapply(views,
           function(.ele) .ele$uid,
           character(1L))
}
getLocksDict <- function(vn, views){
    center1 <- views[[1]]$tracks$center[[1]]$contents[[
        1]]$options$totalLength/2
    locksDict <- rep(list(c(center1, center1, 2)), length(vn))
    names(locksDict) <- vn
    locksDict
}
getLocationOrZoomLocks <- function(views, location=TRUE){
    if(length(views)==1){
        list0L <- setNames(list(), character(0))
        return(list(locksByViewUid = list0L, locksDict = list0L))
    }
    vn <- getViewsName(views)
    llocksDictName <- paste(vn, collapse = ifelse(location, "_", '-'))
    locksDict <- getLocksDict(vn, views)
    locksByViewUid <- as.list(rep(llocksDictName,
                                  length(views)))
    names(locksByViewUid) <- names(locksDict)
    list(
        locksByViewUid = locksByViewUid,
        locksDict = c(
            setNames(list(locksDict), llocksDictName),
            uid = llocksDictName
        )
    )
}
