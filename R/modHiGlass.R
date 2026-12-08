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
            selectInput(
                NS(id, "coolerFolders"),
                'Available Factors:', choices=NULL 
            )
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
                    create_local_viewconf(session=session, uid=uid)
            }
        })
        observeEvent(input[["coolerFiles2"]], {
            uid <- encode_interaction_filepaths(c(dataSource()$dataset,
                                             input[["coolerFolders"]],
                                             input[["coolerFiles2"]]))
            if(get_interaction_pathname(uid)[1]!='FileDoesNotExist'){
                local$viewconf2 <- 
                    create_local_viewconf(session=session, uid=uid)
            }
        })
        output[[paste0("coolViewer", postfix=1)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf1))
        output[[paste0("coolViewer", postfix=2)]] <-
            rendercoolViewer(coolViewer(viewconf=local$viewconf2))
    })
}
