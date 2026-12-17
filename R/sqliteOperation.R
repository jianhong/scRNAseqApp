# sqlite operation
#' @importFrom DBI dbConnect dbDisconnect dbWriteTable dbGetQuery dbSendQuery dbListTables dbClearResult sqlInterpolate dbListFields dbAppendTable dbQuoteIdentifier
#' @importFrom RSQLite SQLite
getDBconn <- function(){
    dbConnect(SQLite(),
              dbname = file.path(.globals$app_path,
                                 .globals$dbFolder,
                                 .globals$credential_path))
}
connectDB <- function(FUN, ...){
    con <- getDBconn()
    on.exit(dbDisconnect(con))
    FUN(conn = con, ...)
}
sendNoreplyQueryToDB <- function(...){
    conn <- getDBconn()
    on.exit(dbDisconnect(conn))
    res <- dbSendQuery(conn = conn, ...)
    dbClearResult(res)
}
#' @importFrom shinymanager read_db_decrypt write_db_encrypt
isEncrypted <- function(){
    db <- connectDB(read_db_decrypt, name = .globals$credentialTableName)
    identical(names(db), c("value", "iv"))
}
getCredential <- function(){
    res <- connectDB(read_db_decrypt, 
                     .globals$credentialTableName,
                     .globals$passphrase)
}
updatCredential <- function(values){
    connectDB(write_db_encrypt,
              value = values,
              name = .globals$credentialTableName,
              passphrase = .globals$passphrase)
}

tableExists <- function(tableName){
    tableName %in% connectDB(dbListTables)
}
fieldExists <- function(field, tableName){
    res <- connectDB(dbGetQuery,
                     statement=paste0('PRAGMA table_info("',
                                      tableName, '")'))$name
    field %in% res
}
getConfigTable <- function(){
    res <- connectDB(read_db_decrypt, .globals$configTableName)
}
replaceNULL <- function(x, by=NA){
    ifelse(is.null(x), by, x)
}
createConfigTable <- function(appconf){
    appData <- lapply(appconf, FUN = function(.ele){
        if(!is(.ele, 'APPconf')){
            stop('Please check the folder privilege')
        }
        c(title=.ele$title,
          id=.ele$id,
          species=.ele$species,
          type=.ele$type,
          markers=paste(markers(.ele), collapse = .globals$configTableSep),
          keywords=paste(.ele$keywords, collapse = .globals$configTableSep),
          groupCol=paste(.ele$groupCol, collapse = .globals$configTableSep),
          ref_bib=trimBib(replaceNULL(.ele$ref$bib)),
          ref_doi=replaceNULL(.ele$ref$doi),
          ref_pmid=replaceNULL(.ele$ref$pmid),
          ref_title=replaceNULL(.ele$ref$entry$title),
          ref_author=paste(.ele$ref$entry$author,
                           collapse = .globals$configTableSep),
          ref_year=replaceNULL(.ele$ref$entry$year),
          ref_journal=replaceNULL(.ele$ref$entry$journal),
          ref_abstract=replaceNULL(.ele$ref$entry$abstract),
          availableDate=file.info(file.path(.globals$datafolder, .ele$id, .globals$filenames$appconf))$ctime,
          updatedDate=file.info(file.path(.globals$datafolder, .ele$id, .globals$filenames$appconf))$mtime)
    })
    appData <- do.call(rbind, appData)
    if(length(dim(appData))==2){
        if(ncol(appData)<16){
            appData[, 'availableDate'] <- Sys.time()
            appData[, 'updatedDate'] <- appData[, 'availableDate']
        }
        colnames(appData) <- c('title', 'id', 'species', 'type', 'markers',
                               'keywords', 'groupCol', 'ref_bib', 'ref_doi',
                               'ref_pmid', 'ref_title', 'ref_author',
                               'ref_year', 'ref_journal', 'ref_abstract',
                               'availableDate', 'updatedDate')
        appData <- as.data.frame(appData)
        appData$locker <- vapply(appData$id, FUN = checkLocker,
                                 FUN.VALUE = logical(1L))
        connectDB(dbWriteTable, name = .globals$configTableName,
                  value = appData, overwrite = TRUE)
    }else{
        stop('No data available.')
    }
}

fixConfigTable <- function(){
    if(!fieldExists('availableDate', .globals$configTableName)){
        appconf <- getAppConfObj(privilege = 'all')
        createConfigTable(appconf)
    }
}
updateConfigTable <- function(appconf){
    if(missing(appconf)){
        appconf <- getAppConfObj(privilege = 'all')
        createConfigTable(appconf)
    }else{
        fixConfigTable()
        if(is(appconf, 'APPconf')){
            appconf <- list(ele=appconf)
        }
        lapply(appconf, function(.ele){
            if(!is(.ele, 'APPconf')){
                stop('Please check the folder privilege')
            }
            query <- paste0('UPDATE ', 
                           .globals$configTableName,
                           ' SET `title`="', .ele$title, '",',
                           ' `species`="', .ele$species, '",',
                           ' `type`="', .ele$type, '",',
                           ' `markers`="',
                           paste(markers(.ele),
                                 collapse = .globals$configTableSep), '",',
                           ' `keywords`="', 
                           paste(.ele$keywords,
                                 collapse = .globals$configTableSep), '",',
                           ' `groupCol`="',
                           paste(.ele$groupCol,
                                 collapse = .globals$configTableSep), '",',
                           ' `ref_bib`="',
                           magicQuote(trimBib(replaceNULL(.ele$ref$bib))), '",',
                           ' `ref_doi`="',
                           replaceNULL(.ele$ref$doi), '",',
                           ' `ref_pmid`="',
                           replaceNULL(.ele$ref$pmid), '",',
                           ' `ref_title`="',
                           replaceNULL(.ele$ref$entry$title), '",',
                           ' `ref_author`="',
                           paste(.ele$ref$entry$author, 
                                 collapse = .globals$configTableSep), '",',
                           ' `ref_year`="',
                           replaceNULL(.ele$ref$entry$year), '",',
                           ' `ref_journal`="',
                           replaceNULL(.ele$ref$entry$journal), '",',
                           ' `ref_abstract`="',
                           replaceNULL(.ele$ref$entry$abstract), '",',
                           ' `updatedDate`=', as.numeric(Sys.time()),
                           ' WHERE id="', .ele$id, '"')
            sendNoreplyQueryToDB(statement = query)
        })
    }
}

updateConfigTblKey <- function(key, feild, value){
    if(missing(key) || missing(feild)){
        stop('Not proper query statement.')
    }
    query <- paste0('UPDATE ', 
                   .globals$configTableName,
                   ' SET ', feild, '="', value, '"',
                   ' WHERE id="', key, '"')
    sendNoreplyQueryToDB(statement = query)
}
updateConfigTblLocker <- function(key, value){
    updateConfigTblKey(key = key, feild = 'locker', value = as.numeric(value))
}

listDatasetInfo <- function(
        feild=c('title', 'id', 'species', 'type', 'availableDate', 'updatedDate')){
    ds <- lapply(feild, function(.ele)
        checkKeyFromConfig(feild=.ele, unique = FALSE))
    ds <- do.call(cbind, ds)
    colnames(ds) <- feild
    rownames(ds) <- ds[, 'id']
    ds <- as.data.frame(ds)
    if('availableDate' %in% feild){
        ds$availableDate <- as.POSIXct(as.numeric(ds$availableDate))
    }
    if('updatedDate' %in% feild){
        ds$updatedDate <- as.POSIXct(as.numeric(ds$updatedDate))
    }
    ds
}

checkKeyFromConfig <- function(key, feild, unique=TRUE){
    fixConfigTable()
    if(missing(key) || length(key)==0){
        # list full references
        query <- paste('SELECT', feild, 'FROM', .globals$configTableName)
    }else{
        # list references by key
        if(length(key)==1){
            query <- paste0('SELECT ', feild, ' FROM ',
                            .globals$configTableName,
                            ' WHERE id="', key, '"')
        }else{
            query <- paste0('SELECT ', feild, ' FROM ',
                            .globals$configTableName,
                            ' WHERE id in ("',
                            paste(key, collapse = '","'), '")')
        }
    }
    res <- unlist(connectDB(dbGetQuery, statement = query))
    if(unique){
        unique(sort(res))
    }else{
        res
    }
}
# list one or full references
listReferences <- function(key){
    ref <- checkKeyFromConfig(key, feild='ref_bib')
    ref <- ref[ref!=""]
    ref
}
makeSortedUnique <- function(x){
    if(length(x)==0) return(x)
    if(length(names(x))==length(x)){
        x <- x[order(names(x))]
    }else{
        x <- sort(x)
    }
    x <- x[!duplicated(x)]
    x
}
# list all datasets
listDatasets <- function(key, privilege='', named=FALSE){
    if(is.null(privilege)){
        privilege <- ''
    }
    ds <- checkKeyFromConfig(key, feild='id', unique=FALSE)
    ds <- unname(ds)
    if(named){
        dsn <- checkKeyFromConfig(key, feild = 'title', unique = FALSE)
        names(ds) <- dsn
    }
    if(privilege=='all'){
        return(makeSortedUnique(ds))
    }
    locker <- checkKeyFromConfig(key, feild = 'locker', unique=FALSE)
    if(privilege=='locked'){
        return(makeSortedUnique(ds[as.logical(locker)]))
    }
    if(any(locker)){
        keep <- mapply(function(.ds, .locker){
            !.locker || grepl(.ds, privilege, fixed = TRUE)
        }, ds, locker)
        return(makeSortedUnique(ds[keep]))
    }else{
        return(makeSortedUnique(ds))
    }
}
# list all species
listSpecies <- function(key){
    checkKeyFromConfig(key, feild='species')
}

# full test search
fulltextsearch <- function(key_words, privilege) {
    # key_words: character vector, e.g. c("thisdataset", "anotherkeywords"). 
    # used by search bar
    if (missing(key_words) || length(key_words) == 0) {
        return(data.frame())
    }
    key_words <- trimws(as.character(key_words))
    key_words <- key_words[nzchar(key_words)]
    if (length(key_words) == 0){
        return(data.frame())
    }
    
    # retrieve data and create a virtual table
    conf <- getAppConf(privilege = privilege)
    conf <- do.call(rbind, conf)
    conf <- conf[, !colnames(conf) %in%
                     c("availableDate", "updatedDate", "locker")]
    
    build_fts_from_matrix <- function(conn, mat, tbl) {
        df <- as.data.frame(mat, stringsAsFactors = FALSE)
        df[] <- lapply(df, as.character) # FTS5 stores text
        qcols <- vapply(names(df), function(x)
            dbQuoteIdentifier(conn, x), character(1))
        dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", tbl))
        dbExecute(con, sprintf("CREATE VIRTUAL TABLE %s USING fts5(%s)",
                               tbl, paste(trimws(qcols), collapse = ", ")))
        dbExecute(con, sprintf("INSERT INTO %s (%s) VALUES (%s)",
                                    tbl, paste(qcols, collapse = ", "),
                                    paste(rep("?", ncol(df)), collapse = ", ")),
                       params = unname(as.list(df)))
        invisible(tbl)
    }
    delete_fts <- function(conn, tbl){
        dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", tbl))
    }
    
    con <- dbConnect(SQLite(), ":memory:")
    tbl <- dbQuoteIdentifier(con, "conf_fts")
    
    build_fts_from_matrix(con, conf, tbl)
    fts_query <- paste0('"',
                        gsub('"', '""', key_words, fixed = TRUE),
                        '"', collapse = " ")
    
    on.exit({
        delete_fts(con, tbl)
        dbDisconnect(con)
    })
    # bm25: lower (more negative) = better match
    sql <- sprintf(
        "SELECT bm25(%s) AS score, id, title FROM %s WHERE %s MATCH ? ORDER BY score", 
        tbl, tbl, tbl
    )
    
    res <- dbGetQuery(con, sql, params = list(fts_query))
    # only return the id and title
    res[, -1, drop=FALSE]
}


intToBin <- function(x) {
    y <- as.integer(x)
    class(y) <- "binmode"
    y <- as.character(y)
    dim(y) <- dim(x)
    y
}

ip2bin <- function(x){
    x <- strsplit(x, "\\.")
    x <- do.call(rbind, x)
    mode(x) <- "integer"
    x <- intToBin(x)
    mode(x) <- "integer"
    d <- dim(x)
    x <- sprintf("%08d", x)
    x <- matrix(x, nrow = d[1], ncol = d[2], byrow = FALSE)
    x <- apply(x, 1, paste, collapse="")
    y <- strsplit(x, "")
    y <- do.call(rbind, y)
    mode(y) <- "integer"
    apply(y, 1, function(.y) sum(.y * 2^rev((seq_along(.y)-1))))
}

touchIPtable <- function(){
    if(!is.null(.globals$IPlocationFilename)){
        if(file.exists(file.path(.globals$app_path,
                                 .globals$dbFolder,
                                 .globals$IPlocationFilename))){
            iptable <- readRDS(file.path(.globals$app_path,
                                         .globals$dbFolder,
                                         .globals$IPlocationFilename))
            connectDB(dbWriteTable, name = .globals$IPlocationTablename,
                      value = iptable, overwrite = TRUE)
            query <- paste0('CREATE UNIQUE INDEX `from` ON ',
                            .globals$IPlocationTablename, '(`from`)')
            sendNoreplyQueryToDB(statement = query)
        }
    }
}
getIPtable <- function(ips){
    if(!tableExists(.globals$IPlocationTablename)){
        return(data.frame(ip=unique(ips)))
    }
    ips <- unique(ips)
    ips <- ips[!is.na(ips)]
    ips <- ips[ips!='']
    if(length(ips)==0){
        return(data.frame(ip=ips))
    }
    ipb <- ip2bin(ips)
    res <- lapply(ipb, function(.ip){
        query <- paste0('SELECT * FROM ',
                        .globals$IPlocationTablename,
                        ' INNER JOIN (SELECT MAX(`from`) AS `start` FROM ',
                        .globals$IPlocationTablename,
                        ' WHERE `from` <= ', .ip,
                        ') AS f ON ', .globals$IPlocationTablename,
                        '.`from` = f.`start`',
                        ' WHERE `to` >= ', .ip)
        connectDB(dbGetQuery, statement = query)
    })
    names(res) <- as.character(ips)
    res <- do.call(rbind, res)
    res$from <- rownames(res)
    res$to <- NULL
    res$start <- NULL ## remove the start column introduced by the inner join
    colnames(res)[colnames(res)=='from'] <- 'ip'
    res
}
touchVisitorTable <- function(count=FALSE){
    counter <- NULL
    if(!tableExists(.globals$counterTableName)){
        counter <- read.delim(.globals$counterFilename, header = TRUE)
    }else{
        query <- paste('SELECT * FROM',
                       .globals$counterTableName)
        counter <- 
            connectDB(dbGetQuery,
                      statement = query)
    }
    if(count) return(counter)
    if(!tableExists(.globals$IPlocationTablename)){
        touchIPtable()
    }
    if(length(counter)){
        if(!all(c('latitude', 'longitude', 'region', 'city') %in%
                colnames(counter))){
            counterIP <- getIPtable(counter$ip)
            counter <- merge(counter, counterIP, by='ip', all.x = TRUE)
            counter <- counter[order(counter$date), ]
            connectDB(dbWriteTable, name = .globals$counterTableName,
                      value = counter, overwrite = TRUE)
        }
    }
}
## visitor table
get_client_ip <- function(request) {
    for(i in c('HTTP_X_REAL_IP', 'HTTP_X_FORWARDED_FOR', 'HTTP_CLIENT_IP')){
        xff <- request[[i]]
        if (!is.null(xff) && nzchar(xff)) {
            return(trimws(strsplit(xff, ",")[[1]][1]))
        }
    }
    return('127.0.0.1')
}
updateVisitorTable <- function(input, output, session){
    touchVisitorTable()
    ## update visitor stats
    update_visitor <- function(){
        req(input$remote_addr)
        current <- Sys.time()
        ip <- isolate(input$remote_addr)
        agent <- isolate(input$remote_agent)
        ## check ip and time not within 10 min
        query <- paste0('SELECT `date` FROM ',
                        .globals$counterTableName,
                        ' WHERE `date` BETWEEN "',
                        current, '" AND "', current+600,
                        '" AND `ip`="', ip, '"')
        res <- connectDB(dbGetQuery, statement = query)
        if(nrow(res)==0){
            ip2loc <- getIPtable(ip)
            ip2loc$date <- as.character(current)
            ip2loc$agent <- agent
            th <- paste(colnames(ip2loc), collapse = "`,`")
            bd <- paste(ip2loc[1, ], collapse = '","')
            query <- paste0('INSERT INTO ', .globals$counterTableName,
                            ' (`', th, '`) VALUES ("', bd, '")')
            sendNoreplyQueryToDB(statement = query)
        }
    }
    observeEvent(input$remote_addr, update_visitor())
    output$total_visitor <- renderPlot({
        counter <- listVisitors(summary=TRUE)
        ggplot(counter, aes(x=.data[["time"]], y=.data[["total"]])) +
            geom_bar(stat = "identity", fill="darkorchid4") +
            theme_minimal() + xlab("") + ylab("visitor counts") +
            theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
    }) %>% bindCache(touchVisitorTable(TRUE))
}
listVisitors <- function(summary=FALSE, ipCounter=FALSE){
    if(summary){
        current <- Sys.time()
        # select ~730 day data 63072000 = 730*60*60*24
        query <- paste0('SELECT strftime("%Y-%m", `date`) AS `time`,',
                        ' count(`ip`) AS total,',
                        ' count(DISTINCT `ip`) AS uniqueIP FROM ',
                        .globals$counterTableName,
                        ' WHERE `date` BETWEEN "',
                        current - 63072000, '" AND "', current,
                        '" GROUP BY `time`')
    }else{
        if(ipCounter){
            query <- paste0('SELECT count(`ip`) AS total, ',
                            ' count(DISTINCT `ip`) AS uniqueIP FROM ',
                            .globals$counterTableName,
                            ' WHERE LOWER(`agent`) NOT LIKE "%bytespider%"',
                            ' AND LOWER(`agent`) NOT LIKE "%ahrefsBot%"',
                            ' AND LOWER(`agent`) NOT LIKE "%semrushBot%"')
        }else{
            query <- paste0('SELECT * FROM ',
                            .globals$counterTableName)
        }
    }
    counter <- connectDB(dbGetQuery, query)
}

## comments table
touchCommentTable <- function(){
    createCommentTable <- function(){
        sql <- paste('CREATE TABLE IF NOT EXISTS', .globals$commentsTableName, 
                     '(id INTEGER PRIMARY KEY,',
                     'uid TEXT NOT NULL,',
                     'email TEXT NOT NULL,',
                     'pid INTEGER DEFAULT 0,',
                     'title TEXT NOT NULL,',
                     'comment TEXT NOT NULL,',
                     'dataset TEXT,',
                     'vote INTEGER NOT NULL DEFAULT 0,',
                     'open INTEGER NOT NULL DEFAULT 1,',
                     "created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%d %H:%M:%S', 'now', 'localtime')),",
                     "updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%d %H:%M:%S', 'now', 'localtime')))")
        sendNoreplyQueryToDB(statement=sql)
    }
    if(!tableExists(.globals$commentsTableName)){
        createCommentTable()
    }else{
        column_names <- connectDB(dbListFields, name=.globals$commentsTableName)
        if(!all(c('id', 'uid', 'email', 'pid', 'title',
                  'comment', 'dataset', 'vote', 'open',
                  'created_at', 'updated_at') %in%
                column_names)){
            availableComments <- listComments(page_size = .globals$totalComments,
                                              full = TRUE, all=TRUE,
                                              touch = FALSE)
            sendNoreplyQueryToDB(paste0("DROP TABLE IF EXISTS ",
                                        .globals$commentsTableName))
            createCommentTable()
            if(nrow(availableComments)>0){
                if(!'pid' %in% colnames(availableComments)){
                    availableComments$pid <- availableComments$id
                }
                if(!'vote' %in% colnames(availableComments)){
                    availableComments$vote <- 0
                }
                connectDB(dbAppendTable, name=.globals$commentsTableName,
                          value=availableComments)
            }
        }
    }
}
countComments <- function(){
    sql <- paste('SELECT COUNT(*) FROM', .globals$commentsTableName)
    connectDB(dbGetQuery, sql)[[1]]
}
distinctCommentsTitles <- function(){
    touchCommentTable()
    sql <- paste("SELECT DISTINCT title FROM",
                 .globals$commentsTableName,
                 "ORDER BY updated_at DESC")
    connectDB(dbGetQuery, sql)$title
}
listComments <- function(page_size, full=FALSE, all=FALSE, touch=TRUE){
    if(touch) touchCommentTable()
    col <- ifelse(full,
                  '*',
                  'id, uid, title, comment, created_at, updated_at, pid, vote')
    where <- ifelse(all, 
                    "", " WHERE open=1")
    query <- paste0("SELECT ", col, " FROM ", .globals$commentsTableName,
                    where,
                    " ORDER BY updated_at DESC LIMIT ", page_size)
    res <- connectDB(dbGetQuery, query)
    if(any(is.na(res$pid))){
        res$pid[is.na(res$pid)] <- res$id[is.na(res$pid)]
    }
    if(any(res$pid==0)){
        res$pid[res$pid==0] <- res$id[res$pid==0]
    }
    res
}
getCommentsById <- function(id){
    query <- paste0("SELECT * FROM ",
                    .globals$commentsTableName,
                    " WHERE id='", id,"'")
    connectDB(dbGetQuery, query)
}
updateComments<- function(id, coln, val){
    con <- getDBconn()
    on.exit(dbDisconnect(con))
    sql <- paste0('UPDATE ', .globals$commentsTableName,
                  " SET ?coln = ?val,",
                  " updated_at = strftime('%Y-%m-%d %H:%M:%S', 'now', 'localtime')",
                  " WHERE id=?id")
    query <- sqlInterpolate(
        conn = con, sql,
        coln=coln, val=val, id=id
    )
    sendNoreplyQueryToDB(statement=query)
}
updateCommentsVote <- function(id){
    stopifnot(is.numeric(id))
    sql <- paste0('UPDATE ', .globals$commentsTableName,
                  " SET `vote` = `vote` + 1",
                  " WHERE id='", id, "'")
    sendNoreplyQueryToDB(statement=sql)
}
insertComments <- function(uid, email, title, comment, dataset, pid){
    touchCommentTable()
    con <- getDBconn()
    on.exit(dbDisconnect(con))
    if(missing(pid)){
        pid <- 0
    }
    sql <- paste0('INSERT INTO ', .globals$commentsTableName,
                  ' (`uid`, `email`, `title`, `comment`, `dataset`, `pid`) ',
                  'VALUES (?uid, ?email, ?title, ?comment, ?dataset, ?pid)')
    query <- sqlInterpolate(
        conn = con, sql,
        uid = uid,
        email = email,
        title = title,
        comment = comment,
        dataset = dataset,
        pid = pid
    )
    res <- dbSendQuery(conn = con, statement = query)
    dbClearResult(res)
}
deleteComments <- function(id){
    sql <- paste("WITH RECURSIVE to_delete(id) AS (",
    "SELECT id FROM", .globals$commentsTableName, "WHERE id=", id,
    "UNION ALL SELECT t.id FROM", .globals$commentsTableName,
    "t INNER JOIN to_delete d ON t.pid = d.id)",
    "DELETE FROM", .globals$commentsTableName,
    "WHERE id IN (SELECT id FROM to_delete)")
    sendNoreplyQueryToDB(sql)
    # sql <- paste0("DELETE FROM ", .globals$commentsTableName,
    #               " WHERE id IN '", id, "' OR pid = '", id, "'")
    # sendNoreplyQueryToDB(statement=sql)
}

setTableLocker <- function(name){
    query <- "CREATE TABLE IF NOT EXISTS app_locks (name TEXT PRIMARY KEY, locked_at TEXT)"
    sendNoreplyQueryToDB(query)
    if(!checkTableLocker(name)){
        sql <- paste0("INSERT INTO app_locks VALUES ('", name,
                      "', datetime('now'))")
        sendNoreplyQueryToDB(sql)
    }
}
releaseTableLocker <- function(name){
    sql <- paste0("DELETE FROM app_locks WHERE name='", name, "'")
    sendNoreplyQueryToDB(sql)
}
checkTableLocker <- function(name){
    sql <- paste0("SELECT COUNT(*) AS locker FROM app_locks WHERE name='",
                  name, "'")
    res <- connectDB(dbGetQuery, statement = sql)
    return(res$locker>0)
}
## gene table
## gene name, expressed datasets
#' @importFrom DBI dbReadTable dbWithTransaction dbExecute dbExistsTable
reWriteGeneTable <- function(){
    on.exit({
        try(releaseTableLocker(.globals$geneSymbolTableName))
    })
    datasets <- listDatasets()
    currentFileInfo <- getCurrentFileInfo("sc1gene", datasets)
    savedFileInfo <- getSavedFileInfo()
    if(isTRUE(identical(currentFileInfo, savedFileInfo))){
        return(invisible(TRUE))
    }else{
        saveFileInfo(currentFileInfo)
    }
    symbols <- lapply(datasets, function(.ele) {
        names(readData("sc1gene", .ele))
    })
    symbols <- data.frame(dataset = rep(datasets, lengths(symbols)),
                          symbol = unlist(symbols))
    symbols <- unique(symbols)
    if(nrow(symbols)==0) return(invisible(TRUE))
    
    if(!connectDB(dbExistsTable, .globals$geneSymbolTableName)){
        symbols$expr <- NA
        connectDB(dbWriteTable, name = .globals$geneSymbolTableName,
                  value = symbols, overwrite = TRUE)
        query <- paste0(
            "CREATE UNIQUE INDEX IF NOT EXISTS idx_ds_sym ON ",
            .globals$geneSymbolTableName, " (dataset, symbol)")
        connectDB(dbSendQuery, statement=query)
    }else{
        con <- getDBconn()
        on.exit(dbDisconnect(con), add=TRUE)
        dbWriteTable(con, "new_data", symbols,
                     temporary = TRUE, overwrite = TRUE)
        dbExecute(
            con,
            "CREATE INDEX IF NOT EXISTS idx_new ON new_data (dataset, symbol)")
        dbExecute(con, 
                  paste0(
                      "CREATE UNIQUE INDEX IF NOT EXISTS idx_ds_sym ON ",
                      .globals$geneSymbolTableName, " (dataset, symbol)"))
        dbWithTransaction(con, {
            # Remove rows whose (dataset, symbol) is not in the new data
            dbExecute(con, paste0(
            "DELETE FROM ",  .globals$geneSymbolTableName,
            " AS t WHERE NOT EXISTS (SELECT 1 FROM new_data AS n ",
            " WHERE n.dataset = t.dataset AND n.symbol  = t.symbol)"))
            
            # Add rows that are new (expr stays NULL)
            dbExecute(con, paste0(
            "INSERT INTO ", .globals$geneSymbolTableName,
            " (dataset, symbol) SELECT n.dataset, n.symbol FROM new_data AS n ",
            " WHERE NOT EXISTS (",
            " SELECT 1 FROM ", .globals$geneSymbolTableName, " AS t ",
            " WHERE t.dataset = n.dataset AND t.symbol  = n.symbol)"))
        })
        dbExecute(con, "DROP TABLE IF EXISTS new_data")
    }
    ## must return value for future_promise.
    return(invisible(TRUE))
}
#' @importFrom promises future_promise "%...>%" "%...!%"
touchGeneTable <- function(updateDB=FALSE){
    if(updateDB || !tableExists(.globals$geneSymbolTableName)){
        setTableLocker(.globals$geneSymbolTableName)
        showMsg <- !is.null(shiny::getDefaultReactiveDomain())
        if(showMsg) {
            showNotification("Checking and Updating the database. Please Don't leave the App.",
                             id='updateGeneTable', 
                             type="warning", duration = 300)
        }
        future_promise(reWriteGeneTable())%...>%
            { 
                if(showMsg) {
                    showNotification("Database integrity checks and potential issue remediation completed.",
                                     id='updateGeneTable', duration = 5)
                }
            } %...!%
            { 
                if(showMsg) {
                showNotification(paste("Error:", conditionMessage(.)),
                                 id='updateGeneTable',
                                 type='error', duration = 5)
                }
            }
    }
}
listGeneSymbols <- function(genes, datasets, like = FALSE, checkExpr = FALSE){
    con <- getDBconn()
    tbl <- dbQuoteIdentifier(con, .globals$geneSymbolTableName)
    on.exit(dbDisconnect(con))
    query <- paste0('SELECT DISTINCT `symbol` FROM ', tbl)
    where <- NULL
    params <- list()
    n <- 1
    if(!missing(datasets)){
        datasets <- datasets[!is.null(datasets)]
        datasets <- datasets[!is.na(datasets)]
        if(length(datasets)==1){
            where <- c(where, '`dataset` = ?')
            params[[n]] <- datasets
            n <- n+1
        }else{
            if(length(datasets)>1){
                d <- paste(rep('?', length(datasets)), collapse = ',')
                for(j in seq_along(datasets)){
                    params[[n]] <- datasets[[j]]
                    n <- n+1
                }
                where <- c(where,
                           paste0('`dataset` IN (', d, ')'))
            }
        }
    }
    if(!missing(genes)){
        genes <- genes[!is.null(genes)]
        genes <- genes[!is.na(genes)]
        genes <- tolower(genes)
        if(length(genes)==1){
            if(like){
                where <- c(where, 'LOWER(`symbol`) LIKE ?')
            }else{
                where <- c(where, 'LOWER(`symbol`) = ?')
            }
            params[[n]] <- genes
            n <- n+1
        }else{
            if(length(genes)>1){
                d <- paste(rep('?', length(genes)), collapse = ',')
                for(j in seq_along(genes)){
                    params[[n]] <- genes[[j]]
                    n <- n+1
                }
                where <- c(where,
                           paste0('LOWER(`symbol`) IN (', d, ')'))
            }
        }
    }
    if(checkExpr){
        ## default is NULL
        ## when user do search, if all expr is 0, the value will be set to 0
        ## and the updated value will not be NULL anymore.
        where <- c(where, '`expr` is NULL')
    }
    if(length(where)){
        query <- paste(query, 'WHERE', paste(where, collapse = ' AND '))
    }
    res <- dbGetQuery(con, query, params=params)
    res$symbol
}

setGeneExprForData <- function(symbol, dataset, expr){
    if(length(symbol)!=length(dataset)){
        return(NULL)
    }
    mapply(FUN=function(.symbol, .dataset, .expr){
        query <- paste0('UPDATE ', .globals$geneSymbolTableName,
                        ' SET `expr` = ', .expr,
                        ' WHERE `symbol` = "', .symbol, '"',
                        ' AND `dataset` = "', .dataset, '"')
        sendNoreplyQueryToDB(statement = query)
    }, symbol, dataset, expr)
}

touchGenename2Symbol <- function(){
    if(!tableExists(.globals$gn2symTableName)){
        gn2sym <- readRDS(
            system.file('extdata', 'gn2sym.rds', package = 'scRNAseqApp'))
        db <- rbind(
            data.frame(gene=gn2sym$unique, name=names(gn2sym$unique)),
            data.frame(gene=unlist(gn2sym$multiple),
                       name=rep(names(gn2sym$multiple),
                                lengths(gn2sym$multiple))))
        db <- unique(db)
        connectDB(dbWriteTable, name = .globals$gn2symTableName,
                  value = db, overwrite = TRUE)
    }
}

mapGeneSymbols <- function(genes){
    genes <- tolower(genes)
    if(length(genes)==1){
        where <- paste0('LOWER(`gene`)="', genes,
                        '" OR LOWER(`name`)="', genes, '"')
    }else{
        genes <- paste(genes, collapse = '","')
        where <- paste0('LOWER(`gene`) IN ("', genes,
                        '") OR LOWER(`name`) IN ("', genes, '")')
    }
    query <- paste0('SELECT `gene` FROM ', .globals$gn2symTableName,
                    ' WHERE ', where)
    rs <- connectDB(dbGetQuery, statement = query)
}

## search key
touchSearchTable <- function(){
    createSearchTable <- function(){
        sql <- paste('CREATE TABLE IF NOT EXISTS', .globals$searchTableName, 
                     '(word TEXT PRIMARY KEY,',
                     'count INTEGER DEFAULT 0)')
        sendNoreplyQueryToDB(statement=sql)
    }
    if(!tableExists(.globals$searchTableName)){
        createSearchTable()
    }
}
updateSearchTable <- function(words){
    if(isTRUE(words!="")){
        touchSearchTable()
        con <- getDBconn()
        on.exit(dbDisconnect(con))
        
        sql <- paste0("INSERT INTO ", .globals$searchTableName,
                      " (word, count) VALUES (?word, 1)",
                      " ON CONFLICT(word) DO UPDATE SET count = count + 1")
        query <- sqlInterpolate(
            conn = con, sql,
            word = words
        )
        res <- dbSendQuery(conn = con, statement = query)
        dbClearResult(res) 
    }
}
listSearchTable <- function(limit=100){
    touchSearchTable()
    query <- paste0("SELECT * FROM ", .globals$searchTableName,
                    " ORDER BY count DESC LIMIT ", limit)
    connectDB(dbGetQuery, query)
}
## for mcools file path
touchMcoolsTable <- function(){
    createMcoolTable <- function(){
        sql <- paste('CREATE TABLE IF NOT EXISTS', .globals$mcoolsTableName, 
                     "(uid TEXT NOT NULL,",
                     " idx INTEGER NOT NULL,",
                     " path TEXT NOT NULL,",
                     " PRIMARY KEY (uid, idx))")
        sendNoreplyQueryToDB(statement=sql)
    }
    if(!tableExists(.globals$mcoolsTableName)){
        createMcoolTable()
    }
}
#' @importFrom digest digest
encode_interaction_filepaths <- function(files){
    raw <- digest(files, algo = "md5", serialize = TRUE, raw = TRUE)
    uid <- chartr("+/", "-_", sub("=+$", "", jsonlite::base64_enc(raw)))  
    touchMcoolsTable()
    con <- getDBconn()
    on.exit(dbDisconnect(con))
    tbl <- dbQuoteIdentifier(con, .globals$mcoolsTableName)
    dbExecute(con,
              paste("INSERT OR IGNORE INTO", tbl, 
                    "(uid, idx, path) VALUES (?, ?, ?)"),
              params = list(rep(uid, length(files)), seq_along(files), files))
    uid
}
decode_interaction_filepaths <- function(uid){
    touchSearchTable()
    con <- getDBconn()
    on.exit(dbDisconnect(con))
    tbl <- dbQuoteIdentifier(con, .globals$mcoolsTableName)
    res <- dbGetQuery(con,
                      paste("SELECT path FROM", tbl, 
                            "WHERE uid = ? ORDER BY idx"),
                      params = list(uid))
    if (nrow(res) == 0) stop("Unknown uid: ", uid)
    res$path
}