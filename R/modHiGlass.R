hiGlassUI <- function(id) {
    tabPanel(
        value = id,
        "HiC heatmaps",
        tabsubTitleUI(
            id,
            'HiC',
            description = paste(
                "In this tab, users can visualise the heatmaps of interactions."
            )
        ),
        fluidRow(
            column(4,
                   selectInput(
                       NS(id, "coolerFolders"),
                       'Available Factors:', choices=NULL 
                   )),
            column(4,
                   tags$br(),
                   actionButton(
                       NS(id, "linkhiglass"),
                       'Copy the views 2 to views 1',
                       icon = icon("angles-left"),
                       width = 300
                   )),
            column(4)
        ),
        fluidRow(
            resizablePlotContainer(
                leftUI=tagList(
                    selectInput(
                        NS0(id, "coolerFiles", postfix=1),
                        'Cooler filename:', choices=NULL),
                    coolViewerOutput(NS0(id, 'coolViewer', postfix=1),
                                     width = '100%',
                                     height= '60vh')
                ),
                rightUI=tagList(
                    selectInput(
                        NS0(id, "coolerFiles", postfix=2),
                        'Cooler filename:', choices=NULL),
                    coolViewerOutput(NS0(id, 'coolViewer', postfix=2),
                                     width = '100%',
                                     height= '60vh')
                )
            )
        )
    )
}


hiGlassServer <- function(id, dataSource, optCrt) {
    moduleServer(id, function(input, output, session) {
        ## subtitle
        output$HiCSubTitle <-
            renderUI({
                h4('Interaction Heatmap')
            })
        ## scan the cooler files
        coolerDirFiles <- get_cooler_factors_and_files(dataSource()$dataset)
        dirs <- coolerDirFiles$dirs
        coolerfiles <- coolerDirFiles$coolerfiles
        updateSelectInput(
            session,
            'coolerFolders',
            'Available Factors:',
            choices = dirs,
            selected = dirs[1]
        )
        observeEvent(input$coolerFolders, {
            if(isTRUE(input$coolerFolders %in% names(coolerfiles))){
                mcf <- coolerfiles[[input$coolerFolders]]
                updateSelectInput(
                    session,
                    'coolerFiles1',
                    "Cooler filename:",
                    choices = mcf,
                    selected = mcf[1]
                )
                if(length(mcf)>1){
                    updateSelectInput(
                        session,
                        'coolerFiles2',
                        "Cooler filename:",
                        choices = mcf,
                        selected = mcf[2]
                    )
                }
            }
        })
        ## plot region
        ### plots
        local <- reactiveValues(viewconf1=default_viewconf,
                                viewconf2=default_viewconf)
        observeEvent(input[["coolerFiles1"]], {
            uid <- encode_interaction_filepaths(c(dataSource()$dataset,
                                             input[["coolerFolders"]],
                                             input[["coolerFiles1"]]))
            if(get_interaction_pathname(uid)[1]!='FileDoesNotExist'){
                local$viewconf1 <- 
                    create_local_viewconf(session=session, uid=uid,
                                          viewname=input[["coolerFiles1"]])
            }
        })
        observeEvent(input[["coolerFiles2"]], {
            uid <- encode_interaction_filepaths(c(dataSource()$dataset,
                                             input[["coolerFolders"]],
                                             input[["coolerFiles2"]]))
            if(get_interaction_pathname(uid)[1]!='FileDoesNotExist'){
                local$viewconf2 <- 
                    create_local_viewconf(session=session, uid=uid,
                                          viewname=input[["coolerFiles2"]])
            }
        })
        observeEvent(input[["linkhiglass"]], {
            # how to resize coolViewer2?
            viewconf1 <- local$viewconf1
            if(!local$viewconf2$views[[1]]$uid %in% 
               vapply(viewconf1$views,
                      function(.ele) .ele$uid,
                      character(1L))){
                viewconf1$views[[length(viewconf1$views)+1]] <-
                    local$viewconf2$views[[1]]
                for(i in seq_along(viewconf1$views)){
                    viewconf1$views[[i]]$layout$w <- 
                        12/length(viewconf1$views)
                }
                for(i in seq_along(viewconf1$views)[-1]){
                    viewconf1$views[[i]]$layout$x <- 
                        sum(vapply(viewconf1$views[seq_len(i-1)],
                                   function(.ele) .ele$layout$w,
                                   numeric(1L)))
                }
                locationlocksDictName <- paste(vapply(viewconf1$views,
                                                      function(.ele) .ele$uid,
                                                      character(1L)),
                                               collapse = "_")
                center1 <- viewconf1$views[[1]]$tracks$center[[1]]$contents[[
                    1]]$options$totalLength/2
                locksDict <- lapply(viewconf1$views, function(.ele){
                    c(center1, center1, 2)
                })
                names(locksDict) <- vapply(viewconf1$views,
                                           function(.ele) .ele$uid,
                                           character(1L))
                locksByViewUid <- as.list(rep(locationlocksDictName,
                                              length(viewconf1$views)))
                names(locksByViewUid) <- names(locksDict)
                viewconf1$locationLocks <- list(
                    locksByViewUid = locksByViewUid,
                    locksDict = c(
                        setNames(list(locksDict), locationlocksDictName),
                        uid = locationlocksDictName
                    )
                )
                zoomlocksDictName <- sub('_', '-', locationlocksDictName)
                locksByViewUid <- as.list(rep(zoomlocksDictName,
                                              length(viewconf1$views)))
                names(locksByViewUid) <- names(locksDict)
                viewconf1$zoomLocks <- list(
                    locksByViewUid = locksByViewUid,
                    locksDict = c(
                        setNames(list(locksDict), zoomlocksDictName),
                        uid = zoomlocksDictName
                    )
                )
                local$viewconf1 <- viewconf1
            }
        })
        output[[paste0("coolViewer", postfix=1)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf1))
        output[[paste0("coolViewer", postfix=2)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf2))
    })
}
