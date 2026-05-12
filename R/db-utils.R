.DB_TEMP_TABLE <- "tempTbl"

.db_validate_identifier <- function(identifier, arg = "identifier") {
    identifier <- as.character(identifier)

    if (length(identifier) != 1L || is.na(identifier) ||
        !grepl("^[A-Za-z0-9_\\.\\[\\]]+$", identifier, perl = TRUE)) {
        stop(arg, " must be a simple SQL identifier.", call. = FALSE)
    }

    identifier
}

.db_escape_sql_literal <- function(x) {
    gsub("'", "''", as.character(x), fixed = TRUE)
}

.db_collapse_sql_values <- function(x) {
    paste(.db_escape_sql_literal(x), collapse = "','")
}

.db_sql_in_values <- function(x) {
    paste0("'", .db_collapse_sql_values(x), "'")
}

.db_named_col_types <- function(types, headers) {
    stats::setNames(types, headers)
}

.db_has_rows <- function(df) {
    is.data.frame(df) && nrow(df) > 0L
}

.db_open_connection <- function(connectionString = db_connection_string()) {
    RODBC::odbcDriverConnect(connectionString)
}

.db_close_connection <- function(dbhandle) {
    if (!is.null(dbhandle)) {
        RODBC::odbcClose(dbhandle)
    }

    invisible(NULL)
}

.db_with_connection <- function(.f, connectionString = db_connection_string()) {
    dbhandle <- .db_open_connection(connectionString)
    on.exit(.db_close_connection(dbhandle), add = TRUE)

    .f(dbhandle)
}

.db_is_sql_error <- function(result) {
    is.character(result) && any(grepl("(^[A-Z0-9]{5}\\s|\\[RODBC\\]|ERROR:|Invalid object name)", result))
}

.db_stop_for_sql_error <- function(result, queryString) {
    if (.db_is_sql_error(result)) {
        stop(
            paste(
                "Database query failed.",
                paste(result, collapse = "\n"),
                paste("Query:", queryString),
                sep = "\n"
            ),
            call. = FALSE
        )
    }

    invisible(result)
}

.db_read_query <- function(queryString, stringsAsFactors = FALSE) {
    .db_with_connection(function(dbhandle) {
        result <- RODBC::sqlQuery(dbhandle, queryString, stringsAsFactors = stringsAsFactors)
        .db_stop_for_sql_error(result, queryString)
        result
    })
}

.db_select_security_query <- function(tableName, securities, columns = "*") {
    tableName <- .db_validate_identifier(tableName, "tableName")
    securitiesString <- .db_sql_in_values(securities)

    glue::glue("SELECT {columns} FROM {tableName} WHERE SecurityID IN ({securitiesString})")
}

.db_drop_all_na_series_rows <- function(df, series_columns) {
    if (length(series_columns) == 0L) {
        return(df)
    }

    df %>%
        dplyr::filter(!(dplyr::if_all(dplyr::all_of(series_columns), ~ is.na(.x))))
}

.db_write_temp_merge <- function(df,
                                 colTypes,
                                 mergeQuery,
                                 saveArgs = list(),
                                 tempTable = .DB_TEMP_TABLE) {
    .db_with_connection(function(dbhandle) {
        temp_created <- FALSE
        on.exit({
            if (temp_created) {
                try(RODBC::sqlDrop(dbhandle, tempTable), silent = TRUE)
            }
        }, add = TRUE)

        baseArgs <- list(
            channel = dbhandle,
            dat = df,
            tablename = tempTable,
            rownames = FALSE,
            safer = TRUE,
            varTypes = colTypes
        )
        baseArgs[names(saveArgs)] <- NULL

        do.call(RODBC::sqlSave, c(baseArgs, saveArgs))
        temp_created <- TRUE

        RODBC::sqlQuery(dbhandle, query = mergeQuery)
    })
}

