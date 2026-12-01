get_field_year <- function() {
    # if month >= 8, field year is current year
    # if month < 8 field year is previous year

    year <- as.numeric(format(Sys.Date(), "%Y"))
    month <- as.numeric(format(Sys.Date(), "%m"))
    if (month >= 8) {
        return(year)
    } else {
        return(year - 1)
    }
}
