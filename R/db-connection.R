# Database Connection String
db_connection_string <- function() {
    service <- "SQL Server"
    passwd <- keyring::key_get(service, username = "nitin")

    glue::glue(
        "driver={service};server=PREDATOR\\SQLEXPRESS;database=MarketData;",
        "Persist Security Info=True;username=nitin;password={passwd}"
    )
}