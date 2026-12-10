# used to create chrom_size info
api_chrom_sizes <- function(uid, output=c('response', 'max_width', 'sizes')) {
    output <- match.arg(output)
    ## load from cooler file
    len_info <- fetch_cooler_lengthinfo(uid)
    sizes <- len_info$chromsizes
    if(length(sizes)==0){
        return(list(status = 500L,
                    headers = list("Content-Type" = "txt/html; charset=utf-8"),
                    body = "Matrix does not exist!"))
    }
    switch (output,
            'response' = {
                cors <- list(
                    "Content-Type"                 = "text/html; charset=utf-8",
                    "Access-Control-Allow-Origin"  = "*",
                    "Access-Control-Allow-Methods" = "GET, OPTIONS"
                )
                sizes <- do.call(rbind, sizes)
                sizes <- paste(sizes[, 1], sizes[, 2], sep='\t')
                sizes <- paste0(paste(sizes, collapse = '\n'), '\n')
                return(list(status = 200L, headers = cors, body = sizes))
            },
            'max_width' = return(sum(vapply(sizes, function(.ele) .ele[[2]], numeric(1L)))),
            'sizes' = return(sizes),
            return(list(chromsizes = sizes))
    )
}

# tileinfo API
# Args:
#   request (django.http.HTTPRequest): The request object
# containing tileset_ids in the 'd' parameter.
# Return:
#   django.http.JsonResponse: A JSON object containing
# the tileset meta-information
api_tilesets <- function() {
    ## ask available tilesets
    ## scan the cooler files
    session <- getDefaultReactiveDomain()
    if(length(session$userData[["defaultdata_dataset"]])==0){
        return(list())
    }
    coolerDirFiles <- get_cooler_factors_and_files(
        session$userData[["defaultdata_dataset"]])
    dirs <- coolerDirFiles$dirs
    coolerfiles <- coolerDirFiles$coolerfiles
    res <- mapply(coolerfiles, names(coolerfiles), FUN=function(fname, group){
        list(
            uuid = encode_interaction_filepaths(
                c(session$userData[["defaultdata_dataset"]],
                  group,
                  fname)),
            name = paste(group, fname),
            datatype = "matrix",
            filetype = "cooler",
            coordSystem = "",
            coordSystem2 = "",
            project_name = getPackageName(),
            private = FALSE 
        )
    }, SIMPLIFY = FALSE)
    return(res)
}
api_tileset_info <- function(uid) {
    path <- get_interaction_pathname(uid)
    if(path[1]=='FileDoesNotExist'){
        return(list())
    }
    info <- list()
    switch(path[1], 
           "mcool" = {
               len_info <- fetch_cooler_lengthinfo(uid)
               normalizations <- cooler_normalizations(path[2])
               info[[uid]] <- list(
                   name = 'localfile',
                   datatype = 'matrix',
                   coordSystem = uid,
                   coordSystem2 = "",
                   
                   resolutions = as.list(len_info$resolutions),
                   max_zoom = length(len_info$resolutions)-1, #len_info$maxZoom,
                   bins_per_dimension = .globals$TILE_SIZE,
                   max_width = len_info$maxWidth,
                   
                   min_pos = list(0.0, 0.0),
                   max_pos = list(len_info$totalLength, len_info$totalLength),
                   
                   transform = list(normalizations),
                   mirror_tiles = "true", # all are symmetric matrices
                   
                   # ── Chromsizes — must be list of [name, size] pairs ───
                   chromsizes = unname(len_info$chromsizes)
               )
           },
           "gene_annotations" = {
               len_info <- fetch_geneanno_lengthinfo(uid)
               info[[uid]] <- list(
                       min_pos = list(0),
                       max_pos = list(len_info$totalLength),
                       max_width = len_info$maxWidth,
                       tile_size = len_info$tile_size,
                       max_zoom = len_info$maxZoom,
                       chromsizes = unname(len_info$chromsizes),
                       name = "Gene Annotations",
                       datatype = "gene-annotation",
                       coordSystem = "",
                       coordSystem2 = ""
               )
           },
           "interactions" = {#bedpe
               len_info <- fetch_loop_lengthinfo(uid)
               info[[uid]] <- list(
                   name = 'loops',
                   datatype = '2d-rectangle-domains',
                   coordSystem = "",
                   coordSystem2 = "",
                   
                   max_zoom = len_info$maxZoom,
                   tile_size = .globals$TILE_SIZE,
                   max_width = len_info$maxWidth,
                   
                   min_pos = list(0.0, 0.0),
                   max_pos = list(len_info$totalLength, len_info$totalLength),
                   
                   # ── Chromsizes — must be list of [name, size] pairs ───
                   chromsizes = unname(len_info$chromsizes)
               )
           })
    
    return(info)
}

get_cooler_path <- function(folder){
    return(file.path(.globals$datafolder, folder, .globals$coolpath))
}

get_cooler_factors_and_files <- function(dataset){
    dirs <- list.dirs(get_cooler_path(dataset))
    coolerfiles <- lapply(dirs, function(.dir){
        dir(.dir, '.mcool', full.names=FALSE) %>%
            sub(pattern='.mcool', replacement='')
    })
    keep <- lengths(coolerfiles)>0
    dirs <- basename(dirs)[keep]
    coolerfiles <- coolerfiles[keep]
    names(coolerfiles) <- dirs
    return(list(
        dirs=dirs, coolerfiles=coolerfiles
    ))
}

encode_interaction_filepaths <- function(files) {
    paste0(
        nchar(files, type = "bytes"), ":", files,
        collapse = ""
    )
}

decode_interaction_filepaths <- function(x) {
    result <- character()
    while (nchar(x, type = "bytes") > 0) {
        colon <- regexpr(":", x, fixed = TRUE)[1]
        n <- as.integer(substr(x, 1, colon - 1))
        start <- colon + 1
        value <- substr(x, start, start + n - 1)
        result <- c(result, value)
        x <- substring(x, start + n)
    }
    result
}

get_interaction_filename <- function(threePath, ext=".mcool"){
    return(file.path(threePath[2], paste0(threePath[3], ext)))
}
get_interaction_pathname <- function(uid){
    cooler_file_str <- decode_interaction_filepaths(uid)
    folder <- cooler_file_str[1]
    if(cooler_file_str[2] %in% 
       c(.globals$geneAnnotationPath, .globals$looppath)){
        # annotation or loops track, 1D
        if(isTRUE(cooler_file_str[2]==.globals$geneAnnotationPath)){
            fileformat <- 'gene_annotations'
            # file must be a geneAnnotationsExonUnions format file
            stopifnot(cooler_file_str[3]==.globals$geneannofilename)
            ext <- '.bed'
        }else{
            # file must keep same prefix name as the mcool
            fileformat <- 'interactions'
            ext <- '.bedpe'
        }
        mcoolUID <- encode_interaction_filepaths(
            cooler_file_str[-c(2, 3)])
    }else{
        fileformat <- 'mcool'
        ext <- '.mcool'
        mcoolUID <- uid
    }
    file <- get_interaction_filename(cooler_file_str, ext=ext)
    f <- file.path(get_cooler_path(folder), file)
    if(file.exists(f)){
        return(c(fileformat, f, mcoolUID))
    }
    return('FileDoesNotExist')
}
convert_mcoolUID_to_annoUID <- function(uid){
    # this is used to convert mcool file uid to gene_annotation uid
    cooler_file_str <- decode_interaction_filepaths(uid)
    encode_interaction_filepaths(
        c(cooler_file_str[1],
          .globals$geneAnnotationPath,
          .globals$geneannofilename,
          cooler_file_str[2],
          cooler_file_str[3]))
}
convert_mcoolUID_to_loopUID <- function(uid){
    # this is used to convert mcool file uid to bedpe uid
    cooler_file_str <- decode_interaction_filepaths(uid)
    encode_interaction_filepaths(
        c(cooler_file_str[1],
          .globals$looppath,
          cooler_file_str[3],
          cooler_file_str[2],
          cooler_file_str[3]))
}
fetch_cooler_lengthinfo <- function(uid){
    path <- get_interaction_pathname(uid)
    if(isTRUE(path[1]!='mcool')){
        return(list())
    }
    path <- path[2]
    res <- sort(as.integer(cooler_resolutions(path)))
    chromNames <- cooler_chromosomes(path)
    chromLengths <- cooler_chrLen(path)
    chromsizes <- Map(list, chromNames, chromLengths)
    totalLength <- sum(chromLengths)
    #maxRes <- max(res)
    minRes <- min(res)
    perBlock <- minRes * .globals$TILE_SIZE
    ## the max zoom levels need to cover the whole genome when using the best resolution.
    maxZoom <- ceiling(log2(totalLength/perBlock))
    maxWidth <- minRes * .globals$TILE_SIZE * 2^maxZoom
    return(list(
        resolutions = res,
        chromsizes = chromsizes,
        totalLength = totalLength,
        maxWidth = maxWidth,
        maxZoom = maxZoom,
        perBlock = perBlock
    ))
}

fetch_geneanno_lengthinfo <- function(uid){
    path <- get_interaction_pathname(uid)
    if(isTRUE(path[1]!='gene_annotations')){
        return(list())
    }
    len_info <- fetch_cooler_lengthinfo(path[3])
    tile_size <- 1024
    minRes <- 100
    perBlock <- minRes * tile_size
    ## the max zoom levels need to cover the whole genome when using the best resolution.
    maxZoom <- ceiling(log2(len_info$totalLength/perBlock))
    maxWidth <- minRes * tile_size * 2^maxZoom
    return(list(
        chromsizes = len_info$chromsizes,
        totalLength = len_info$totalLength,
        maxWidth = maxWidth,
        maxZoom = maxZoom,
        perBlock = perBlock,
        tile_size = tile_size
    ))
}

fetch_loop_lengthinfo <- function(uid){
    path <- get_interaction_pathname(uid)
    if(isTRUE(path[1]!='interactions')){
        return(list())
    }
    len_info <- fetch_cooler_lengthinfo(path[3])
    res <- sort(as.integer(cooler_resolutions(
        get_interaction_pathname(path[3])[2])))
    minRes <- min(res)
    perBlock <- minRes * .globals$TILE_SIZE
    ## the max zoom levels need to cover the whole genome when using the best resolution.
    maxZoom <- ceiling(log2(len_info$totalLength/perBlock))
    maxWidth <- minRes * .globals$TILE_SIZE * 2^maxZoom
    return(list(
        chromsizes = len_info$chromsizes,
        totalLength = len_info$totalLength,
        maxWidth = maxWidth,
        maxZoom = maxZoom,
        perBlock = perBlock
    ))
}

# tile API
api_tiles <- function(tile_ids) {
    tiles <- lapply(tile_ids, function(tid) {
        parts <- strsplit(tid, "\\.")[[1]]
        uid   <- parts[1]
        z     <- as.integer(parts[2])
        x     <- as.integer(parts[3])
        y     <- if (length(parts) >= 4) as.integer(parts[4]) else NULL
        path <- get_interaction_pathname(uid)
        if(path[1]=='FileDoesNotExist'){
            return(list())
        }
        switch(path[1],
               "mcool"= fetch_cooler_tile(path[2], z, x, y),
               'gene_annotations' = fetch_gene_tile(path[2], z, x, uid),
               'interactions' = fetch_loop_tile(path[2], z, x, y, uid))
        
    })
    names(tiles) <- tile_ids
    
    return(tiles)
}


#' @importFrom base64enc base64encode
encodeing <- function(m){
    m_float32 <- matrix(as.single(m), nrow = nrow(m))
    raw_data <- writeBin(as.vector(m_float32), raw(), size = 4)
    base64encode(raw_data)
}

# .mcool via rhdf5
fetch_cooler_tile <- function(path, z, x, y) {
    res <- cooler_resolutions(path)# res is characters from maximal to lowest
    res_z <- res[z+1]
    tileSize <- .globals$TILE_SIZE
    # read bins and pixels at this resolution...
    if(x<y){
        mat <- t(cooler_pixels(coolfile=path, resolution=res_z,
                               bin1_start=x*tileSize, bin2_start=y*tileSize,
                               wid1=tileSize, wid2=tileSize,
                               normalization='balanced'))
    }else{
        mat <- cooler_pixels(coolfile=path, resolution=res_z,
                             bin1_start=y*tileSize, bin2_start=x*tileSize,
                             wid1=tileSize, wid2=tileSize,
                             normalization='balanced')
    }
    
    mat[is.na(mat)] <- 0
    list(
        dtype  = "float32",
        shape  = list(tileSize, tileSize),
        size = 1, #as.integer(res_z),
        min_value = 0.0,
        max_value = max(mat, na.rm = TRUE),
        dense  = encodeing(mat),
        tilePos = list(x,y)
    )
}

fetch_gene_tile <- function(path, z, x, uid){
    anno <- read.delim(path, header=FALSE)
    len_info <- fetch_geneanno_lengthinfo(uid)
    offsets <- c(0, head(cumsum(
        vapply(len_info$chromsizes,
               FUN=`[[`, FUN.VALUE=numeric(1L), i=2,
               USE.NAMES = FALSE)), -1))
    names(offsets) <- names(len_info$chromsizes)
    max_width <- len_info$maxWidth
    W_z <- max_width/(2^z)
    start <- x*W_z
    end <- start + W_z
    anno_global_start <- anno$V2 + offsets[anno$V1]
    anno_global_end <- anno$V3 + offsets[anno$V1]
    keep <- anno_global_start>=start &
        anno_global_end<=end
    anno$V2 <- anno_global_start
    anno$V3 <- anno_global_end
    anno <- anno[keep, ,
                 drop=FALSE]
    if(nrow(anno)==0){
        return(list())
    }
    anno <- anno[order(anno$V5, decreasing = TRUE), , drop=FALSE]
    anno <- head(anno, n=1000)
    rownames(anno) <- NULL
    res <- apply(anno, 1, function(.ele){
        .ele <- unname(.ele)
        .ele <- gsub('^\\s+', '', .ele)
        list(
            xStart = as.integer(.ele[2]),
            xEnd = as.integer(.ele[3]),
            chrOffset = 0, #unname(offsets[.ele[1]]),
            importance = as.integer(.ele[5]),
            uid = .ele[8],
            fields = .ele
        )
    }, simplify = FALSE)
}

fetch_loop_tile <- function(path, z, x, y, uid){
    loops <- read.delim(path, header=FALSE, comment.char = '#')
    if(ncol(loops)<7){
        return(list())
    }
    loops <- loops[, seq_len(7), drop=FALSE]
    len_info <- fetch_loop_lengthinfo(uid)
    offsets <- c(0, head(cumsum(
        vapply(len_info$chromsizes,
               FUN=`[[`, FUN.VALUE=numeric(1L), i=2,
               USE.NAMES = FALSE)), -1))
    names(offsets) <- names(len_info$chromsizes)
    max_width <- len_info$maxWidth
    W_z <- max_width/(2^z)
    start1 <- x*W_z
    end1 <- start1 + W_z
    start2 <- y*W_z
    end2 <- start2 + W_z
    # the loops is shift to left, don't know the reason.
    loops_global_start1 <- loops$V2 + offsets[loops$V1]
    loops_global_end1 <- loops$V3 + offsets[loops$V1]
    loops_global_start2 <- loops$V5 + offsets[loops$V4]
    loops_global_end2 <- loops$V6 + offsets[loops$V4]
    keep <- (loops_global_start1>=start1 &
        loops_global_end1<=end1) |
        (loops_global_start2>=start2 &
             loops_global_end2<=end2)
    loops$V2 <- loops_global_start1 + 2^16 # this is a bug. don't know the reason.
    loops$V3 <- loops_global_end1 + 2^16
    loops$V5 <- loops_global_start2 + 2^16
    loops$V6 <- loops_global_end2 + 2^16
    loops <- loops[keep, , drop=FALSE]
    loops <- loops[order(loops$V7, decreasing = TRUE), , drop=FALSE]
    loops <- head(loops, n=1000)
    rownames(loops) <- NULL
    res <- apply(loops, 1, function(.ele){
        .ele <- unname(.ele)
        .ele <- gsub('^\\s+', '', .ele)
        list(
            uid = paste(.ele[c(1, 2, 4, 5)], collapse = '_'),
            importance = as.numeric(.ele[7]),
            xStart = as.integer(.ele[2]),
            xEnd = as.integer(.ele[3]),
            yStart = as.integer(.ele[5]),
            yEnd = as.integer(.ele[6]),
            fields = .ele[seq.int(7)]
        )
    }, simplify = FALSE)
}

# auto complete
api_autocomplete <- function(uid, q){
    if(missing(q) || missing(uid)){
        return(list())
    }
    path <- get_interaction_pathname(uid)
    if(path[1]=='FileDoesNotExist'){
        return(list())
    }
    anno <- read.delim(path[2], header=FALSE)
    anno <- anno[grepl(q, anno[, 4, drop=TRUE]), , drop=FALSE]
    if(nrow(anno)==0){
        return(list())
    }
    len_info <- fetch_geneanno_lengthinfo(uid)
    offsets <- c(0, head(cumsum(
        vapply(len_info$chromsizes,
               FUN=`[[`, FUN.VALUE=numeric(1L), i=2,
               USE.NAMES = FALSE)), -1))
    names(offsets) <- names(len_info$chromsizes)
    # expand 50K distance.
    anno$V2 <- anno$V2 + offsets[anno$V1] - 50000
    anno$V2[anno$V2<0] <- 0
    anno$V3 <- anno$V3 + offsets[anno$V1] + 50000
    anno <- anno[order(anno$V5, decreasing = TRUE), ]
    anno <- head(anno, n=20)
    rownames(anno) <- NULL
    res <- apply(anno, 1, function(.ele){
        .ele <- unname(.ele)
        .ele <- gsub('^\\s+', '', .ele)
        list(
            chr = .ele[1],
            txStart = as.integer(.ele[2]),
            txEnd = as.integer(.ele[3]),
            score = as.integer(.ele[5]),
            geneName = .ele[4]
        )
    }, simplify = FALSE)
}