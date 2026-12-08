make_app <- function(ui, server, ...) {
    shiny_app <- shinyApp(ui, server, ...)
    current_handler <- shiny_app$httpHandler
    shiny_app$httpHandler <- function(req){
        path <- req$PATH_INFO
        
        # API routes
        if (grepl(paste0("^", .globals$api_path), path)) {
            return(api_router(req))
        }
        
        # Everything else Shiny default
        current_handler(req)
    }
    
    return(shiny_app)
}

#' @importFrom jsonlite toJSON
api_router <- function(req){
    # Try API routes first
    path  <- req$PATH_INFO
    query <- parseQueryString(req$QUERY_STRING)
    cors <- list(
        "Content-Type"                 = "application/json",
        "Access-Control-Allow-Origin"  = "*",
        "Access-Control-Allow-Methods" = "GET, OPTIONS"
    )

    default_path <- function(path) paste0("^", .globals$api_path, '/', path)
    if (grepl(default_path("tileset_info"), path)) {
        body <- api_tileset_info(query$d)
    }else if (grepl(default_path("tilesets"), path)) { # must before tiles
        body <- api_tilesets()
    }else if (grepl(default_path("tiles"), path)) {
        body <- api_tiles(query[names(query)=='d'])
    }else if (grepl(default_path("chrom-sizes"), path)) {
        body <- api_chrom_sizes(query$id, output='response')
    }else if(grepl(default_path("suggest"), path)){
        body <- api_autocomplete(query$d, query$ac)
    }else{
        return(list(
            status  = 404L,
            headers = list("Content-Type" = "application/json"),
            body    = list(error = "Unknown endpoint")
        ))
    }
    if(!is.null(body$status)){
        ## response
        return(body)
    }
    if(!is.null(body$error)){
        return(
            list(
                status  = 404L,
                headers = list("Content-Type" = "application/json"),
                body    = body
            )
        )
    }
    body <- toJSON(body, auto_unbox = TRUE)
    return(list(status = 200L, headers = cors, body = charToRaw(body)))
}
