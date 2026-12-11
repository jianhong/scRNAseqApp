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
    indexes <- get_bin1_offset_cached(coolfile, resolution)
    rootName <- coolfileRootName(coolfile)
    pixelsName <- coolfilePathName(rootName, resolution, "pixels")
    binsWeight <- coolfilePathName(rootName, resolution,
                                   paste0("bins/", normalization))
    on.exit(h5closeAll())
    h5closeAll()
    len_offset <- length(indexes)
    if(bin1_start+1>len_offset){
        return(matrix(0, nrow=wid1, ncol = wid2))
    }
    wid1_real <- min(wid1, len_offset-bin1_start)
    wid2_real <- min(wid2, len_offset-bin2_start)
    
    row_end <- min(bin1_start + wid1_real, bin2_start + wid2_real)
    if (row_end <= bin1_start) return(matrix(0, nrow = wid1, ncol = wid2))
    
    off <- indexes # raw array, 0-based values, length = nbins + 1
    first <- off[bin1_start + 1] # 0-based index of first pixel in band
    n <- off[row_end + 1] - first # number of pixels in the band
    if (isTRUE(is.na(n) | n <= 0)) return(matrix(0, nrow = wid1, ncol = wid2))
    # Read ONLY bin2_id for the band (start is 1-based in rhdf5)
    b2 <- h5read(coolfile, paste0(pixelsName, "/bin2_id"),
                 start = first + 1, count = n)
    keep <- which(b2 >= bin2_start & b2 < bin2_start + wid2_real)
    if (length(keep) == 0L) return(matrix(0, nrow = wid1, ncol = wid2))
    # Read count only for the span that contains kept pixels, then subset
    rng <- range(keep)
    cnt <- h5read(coolfile, paste0(pixelsName, "/count"),
                  start = first + rng[1],
                  count = rng[2] - rng[1] + 1)[keep - rng[1] + 1]
    # Recover bin1_id from offsets instead of reading it
    b1 <- findInterval(first + keep - 1, off) - 1L
    pixels_chunk <- data.frame(bin1_id = b1, bin2_id = b2[keep], count = cnt)
    
    read_weights <- function(coolfile, name, start0, n_real, wid) {
        w <- rep(NA_real_, wid)                  # padding stays NA
        if (n_real > 0L) {
            v <- as.numeric(h5read(coolfile, name = name,
                                   start = start0 + 1, # 0-based -> 1-based
                                   count = n_real))
            v[is.nan(v)] <- NA_real_
            w[seq_len(n_real)] <- v
        }
        w
    }
    nbins     <- len_offset - 1L
    wid1_real <- max(0L, min(wid1, nbins - bin1_start))
    wid2_real <- max(0L, min(wid2, nbins - bin2_start))
    w1 <- read_weights(coolfile, binsWeight, bin1_start, wid1_real, wid1)
    w2 <- read_weights(coolfile, binsWeight, bin2_start, wid2_real, wid2)
    
    pixels_chunk$w1 <- w1[pixels_chunk$bin1_id - bin1_start+1]
    pixels_chunk$w2 <- w2[pixels_chunk$bin2_id - bin2_start+1]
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
.cool_cache <- new.env(parent = emptyenv())
get_bin1_offset_cached <- function(coolfile, res) {
    key <- paste(coolfile, res)
    if (is.null(.cool_cache[[key]])) {
        .cool_cache[[key]] <- 
            as.numeric(cooler_indexes(coolfile, res)$bin1_offset)
    }
    .cool_cache[[key]]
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
