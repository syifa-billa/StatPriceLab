#' Analyze Food Price Disparities
#'
#' @description
#' Measures price disparities for each commodity by calculating
#' the minimum price, maximum price, absolute price range,
#' and percentage price range across the observations.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   The date column is not used in the calculations.
#'   Price values are converted to numeric, and non-finite,
#'   missing, or non-positive values are treated as missing.
#'
#' @return A data.frame containing one row per commodity,
#'   with the following columns:
#'   \describe{
#'     \item{Komoditas}{The commodity name.}
#'     \item{Harga_Minimum}{The minimum valid price.}
#'     \item{Harga_Maksimum}{The maximum valid price.}
#'     \item{Rentang_Harga}{The absolute price range, calculated
#'       as the maximum price minus the minimum price.}
#'     \item{Rentang_Persen}{The percentage price range relative
#'       to the minimum price, rounded to two decimal places.}
#'   }
#'
#' @details
#' The percentage price range is calculated as
#' (maximum price - minimum price) / minimum price * 100.
#' If a commodity has no valid prices, its price statistics
#' are returned as NA.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03")),
#'   Beras = c(100, 110, 105),
#'   Gula = c(14000, 14500, 14200)
#' )
#' pangan_disparitas(data)
pangan_disparitas <-
function (data)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    hasil <- lapply(names(data)[-1], function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        valid <- x[!is.na(x)]
        if (length(valid) == 0) {
            harga_min <- NA_real_
            harga_max <- NA_real_
            rentang <- NA_real_
            rentang_persen <- NA_real_
        }
        else {
            harga_min <- min(valid)
            harga_max <- max(valid)
            rentang <- harga_max - harga_min
            rentang_persen <- (harga_max - harga_min)/harga_min *
                100
        }
        data.frame(Komoditas = nama, Harga_Minimum = harga_min,
            Harga_Maksimum = harga_max, Rentang_Harga = rentang,
            Rentang_Persen = rentang_persen)
    })
    hasil <- do.call(rbind, hasil)
    rownames(hasil) <- NULL
    hasil$Rentang_Persen <- round(hasil$Rentang_Persen, 2)
    hasil
}
