# codes for cooler
#' @importFrom rhdf5 H5Fopen h5closeAll h5ls h5read
checkCoolFile <- function(coolfile){
    stopifnot(length(coolfile)==1)
    stopifnot(is.character(coolfile) || is(coolfile, "H5IdComponent"))
    if(is.character(coolfile)){
        coolfile <- H5Fopen(coolfile, flags="H5F_ACC_RDONLY")
    }
    return(coolfile)
}
isMcool <- function(coolfile){
    coolRootName <- coolfileRootName(coolfile)
    return(coolRootName[1]!='')
}

coolfileRootName <- function(coolfile){
    coolfile <- checkCoolFile(coolfile)
    level1 <- h5ls(coolfile, recursive = FALSE)$name
    if(all(c("bins", "chroms", "indexes", "pixels") %in%
           level1)){
        return('')
    }else{
        return(level1)
    }
}

coolfileGetByPath <- function(coolfile, resolution, subPath){
    coolfile <- checkCoolFile(coolfile)
    if(!isMcool(coolfile)){
        res0 <- ""
    }else{
        available_res <- cooler_resolutions(coolfile)
        if(!resolution %in% available_res){
            stop(paste("The given resolution is not available in file.",
                       "Available resolutions: ",
                       paste(available_res, collapse = ","), "."
            ))
        }
        coolfileRootName <- coolfileRootName(coolfile)
        res0 <- paste(coolfileRootName, resolution, sep='/')
    }
    if(!missing(subPath)){
        subPath <- subPath[1]
        if(subPath!="" && !is.na(subPath)){
            res0 <- paste(res0, subPath, sep='/')
        }
    }
    h5read(coolfile, res0)
}

cooler_indexes <- function(coolfile, resolution){
    coolfileGetByPath(coolfile, resolution, "indexes")
}

coolfilePathName <- function(rootName, resolution, subPath){
    stopifnot(is.character(subPath) && length(subPath)==1)
    ifelse(subPath %in% rootName, subPath,
           paste(rootName, resolution, subPath, sep="/"))
}

cooler_pixels <- function(coolfile, resolution,
                          bin1_start, bin2_start,# 0 index
                          wid1, wid2,
                          normalization='balanced'){
    if(normalization=='balanced'){
        normalization <- 'weight'
    }
    if(!isMcool(coolfile)) {
        resolution <- NULL
    } else{
        resolution <- format(resolution, scientific = FALSE)
    }
    indexes <- cooler_indexes(coolfile, resolution)
    rootName <- coolfileRootName(coolfile)
    pixelsName <- coolfilePathName(rootName, resolution, "pixels")
    binsWeight <- coolfilePathName(rootName, resolution, "bins/weight")
    on.exit(h5closeAll())
    h5closeAll()
    len_offset <- length(indexes$bin1_offset)
    if(bin1_start+1>len_offset){
        return(matrix(0, nrow=wid1, ncol = wid2))
    }
    wid1_real <- min(wid1, len_offset-bin1_start)
    wid2_real <- min(wid2, len_offset-bin2_start)
    bin1_end <- bin1_start + wid1_real
    pixels_chunk <- as.data.frame(
        h5read(coolfile, name=pixelsName,
               start = indexes$bin1_offset[bin1_start+1],
               count = indexes$bin1_offset[bin1_end]-
                   indexes$bin1_offset[bin1_start+1]))
    w1 <- h5read(coolfile, name=binsWeight,
                 start = bin1_start, count = wid1_real)[seq.int(wid1)]
    w2 <- h5read(coolfile, name=binsWeight,
                 start = bin2_start, count = wid2_real)[seq.int(wid2)]
    w1[is.nan(w1)] <- NA
    w2[is.nan(w2)] <- NA
    pixels_chunk <- pixels_chunk[
        pixels_chunk$bin2_id >= bin2_start &
            pixels_chunk$bin2_id < bin2_start+wid2_real &
            pixels_chunk$bin1_id >= bin1_start &
            pixels_chunk$bin1_id < bin1_start+wid1_real,
        , drop=FALSE]
    
    pixels_chunk$w1 <- w1[pixels_chunk$bin1_id - bin1_start+2]
    pixels_chunk$w2 <- w2[pixels_chunk$bin2_id - bin2_start+2]
    pixels_chunk$balanced_count <-
        pixels_chunk$count * pixels_chunk$w1 * pixels_chunk$w2
    dense_matrix <- matrix(data=0, nrow=wid1, ncol=wid2)
    row_indices <- pixels_chunk$bin1_id - bin1_start + 1
    col_indices <- pixels_chunk$bin2_id - bin2_start + 1
    dense_matrix[matrix(c(row_indices, col_indices,
                          col_indices, row_indices), ncol = 2)] <-
        pixels_chunk$balanced_count
    if(wid1_real<.globals$TILE_SIZE){
        dense_matrix[, seq(wid1_real+1, .globals$TILE_SIZE)] <- 0
    }
    if(wid2_real<.globals$TILE_SIZE){
        dense_matrix[seq(wid2_real+1, .globals$TILE_SIZE), ] <- 0
    }
    return(dense_matrix)
}

cooler_resolutions <- function(file){
    if(isMcool(file)){
        coolfile <- checkCoolFile(file)
        coolfileRootName <- coolfileRootName(coolfile)
        res <- h5ls(coolfile&coolfileRootName, recursive = FALSE)$name
        return(res[order(as.numeric(res), decreasing = TRUE)])
    }else{
        return(NULL)
    }
}

cooler_chromosomes <- function(file){
    coolfile <- checkCoolFile(file)
    if(isMcool(file)){
        coolfileRootName <- coolfileRootName(coolfile)
        res <- h5ls(coolfile&coolfileRootName, recursive = FALSE)$name
        res <- res[which.max(as.numeric(res))]
        chroms <- h5read(coolfile,
                         coolfilePathName(coolfileRootName, res, "chroms"))$name
    }else{
        chroms <- h5read(coolfile, "chroms")$name
    }
    chroms
}

cooler_chrLen <- function(file){
    coolfile <- checkCoolFile(file)
    if(isMcool(file)){
        coolfileRootName <- coolfileRootName(coolfile)
        res <- h5ls(coolfile&coolfileRootName, recursive = FALSE)$name
        res <- res[which.max(as.numeric(res))]
        chrLen <- h5read(
            coolfile,
            coolfilePathName(coolfileRootName, res, "chroms"))$length
    }else{
        chrLen <- h5read(coolfile, "chroms")$length
    }
    chrLen
}

cooler_normalizations <- function(file){
    coolfile <- checkCoolFile(file)
    if(isMcool(file)){
        coolfileRootName <- coolfileRootName(coolfile)
        resolutions <- cooler_resolutions(file)
        available_normalization <- lapply(resolutions, function(res){
            mcool_header <- h5ls(coolfile&coolfileRootName&res&"bins",
                                 recursive = FALSE)$name
            setdiff(mcool_header, c("chrom", "start", "end"))
        })
        available_normalization <- Reduce(intersect, available_normalization)
    }else{
        mcool_header <- h5ls(coolfile&"bins", recursive = FALSE)$name
        available_normalization <- setdiff(mcool_header,
                                           c("chrom", "start", "end"))
    }
    available_normalization[available_normalization=='weight'] <- 'balanced'
    c('NONE', available_normalization)
}
