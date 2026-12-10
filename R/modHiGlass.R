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
            column(
                8,
                fluidRow(
                    column(6,
                           selectInput(
                               NS(id, "coolerFolders"),
                               'Available Factors:', choices=NULL 
                           )),
                    column(6)
                ),
                fluidRow(
                    column(6,
                           selectInput(
                               NS0(id, "coolerFiles", postfix=1),
                               'Cooler viewer 1:', choices=NULL, multiple=TRUE)),
                    column(6,
                           selectInput(
                               NS0(id, "coolerFiles", postfix=2),
                               'Cooler viewer 2:', choices=NULL),
                           actionButton(
                               NS(id, "linkhiglass"),
                               'Copy the views 2 to views 1',
                               icon = icon("angles-left")
                           ))
                )),
            column(4,
                   tagList(
                       coolViewerOutput(NS0(id, 'coolViewer', postfix=2),
                                        width = '100%',
                                        height= '300px')
                   ))
        ),
        fluidRow(
            tagList(
                coolViewerOutput(NS0(id, 'coolViewer', postfix=1),
                                 width = '100%',
                                 height= '60vh')
            )
        )
    )
}

#' @importFrom utils tail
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
                    "Cooler viewer 1:",
                    choices = mcf,
                    selected = head(mcf, n=2)
                )
                if(length(mcf)>1){
                    updateSelectInput(
                        session,
                        'coolerFiles2',
                        "Cooler viewer 2:",
                        choices = mcf,
                        selected = tail(mcf, n=1)
                    )
                }
            }
        })
        ## plot region
        ### plots
        local <- reactiveValues(viewconf1=default_viewconf,
                                viewconf2=default_viewconf)
        observeEvent(input[["coolerFiles1"]], {
            uid <- vapply(input[["coolerFiles1"]], function(.ele){
                encode_interaction_filepaths(c(dataSource()$dataset,
                                               input[["coolerFolders"]],
                                               .ele))},
                character(1L))
            if(get_interaction_pathname(uid[[1]])[1]!='FileDoesNotExist'){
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
                                          viewname=input[["coolerFiles2"]],
                                          showbottom=TRUE)
            }
        })
        observeEvent(input[["linkhiglass"]], {
            # how to resize coolViewer2?
            viewconf1 <- local$viewconf1
            if(!local$viewconf2$views[[1]]$uid %in% 
               vapply(viewconf1$views,
                      function(.ele) .ele$uid,
                      character(1L))){
                wid <- max(floor(12/(length(viewconf1$views)+1)), 3)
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
                viewconf1$locationLocks <- 
                    getLocationOrZoomLocks(viewconf1$views, location = TRUE)
                viewconf1$zoomLocks <- 
                    getLocationOrZoomLocks(viewconf1$views, location = FALSE)
                local$viewconf1 <- viewconf1
            }
        })
        output[[paste0("coolViewer", postfix=1)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf1))
        output[[paste0("coolViewer", postfix=2)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf2))
    })
}
