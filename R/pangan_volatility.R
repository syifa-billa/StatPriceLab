#' Analyze Food Price Volatility
#'
#' @description
#' Measures food price volatility for each commodity using
#' the standard deviation of consecutive percentage price
#' changes. Calculates daily and annualized volatility and
#' classifies commodities into relative volatility categories.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are converted to numeric, and non-finite,
#'   missing, or non-positive values are treated as missing.
#'
#' @return A data.frame containing one row per commodity,
#'   with the following columns:
#'   \describe{
#'     \item{Komoditas}{The commodity name.}
#'     \item{Jumlah_Perubahan_Valid}{The number of valid
#'       consecutive percentage price changes.}
#'     \item{Volatilitas_Harian}{The standard deviation of
#'       valid percentage price changes, rounded to four
#'       decimal places.}
#'     \item{Volatilitas_Tahunan}{Annualized volatility,
#'       calculated by multiplying daily volatility by the
#'       square root of 252, rounded to four decimal places.}
#'     \item{Kategori}{The relative volatility category:
#'       "Rendah", "Sedang", or "Tinggi".}
#'   }
#'
#' @details
#' Percentage price changes are calculated between consecutive
#' valid observations. Daily volatility is calculated using the
#' standard deviation of these percentage changes when at least
#' two valid changes are available. Annualized volatility is
#' calculated as daily volatility multiplied by sqrt(252),
#' assuming 252 trading or observation days per year.
#'
#' Volatility categories are determined using the one-third
#' and two-thirds quantiles of daily volatility across
#' commodities. Commodities with missing volatility values
#' receive an NA category.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date("2023-01-01") + 0:5,
#'   Beras = c(100, 103, 101, 108, 105, 110),
#'   Gula = c(14000, 14050, 14100, 14000, 14200, 14300),
#'   Minyak = c(15000, 15200, 14900, 15300, 15100, 15500)
#' )
#' pangan_volatility(data)
pangan_volatility <-
function (data)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    hasil <- lapply(names(data)[-1], function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        sebelumnya <- c(NA_real_, utils::head(x, -1))
        valid <- !is.na(x) & !is.na(sebelumnya)
        perubahan_persen <- (x[valid] - sebelumnya[valid])/sebelumnya[valid] *
            100
        sd_harian <- if (length(perubahan_persen) >= 2) {
            stats::sd(perubahan_persen)
        }
        else {
            NA_real_
        }
        data.frame(Komoditas = nama, Jumlah_Perubahan_Valid = length(perubahan_persen),
            Volatilitas_Harian = sd_harian, Volatilitas_Tahunan = sd_harian *
                sqrt(252))
    })
    hasil <- do.call(rbind, hasil)
    rownames(hasil) <- NULL
    batas <- stats::quantile(hasil$Volatilitas_Harian, probs = c(1/3,
        2/3), na.rm = TRUE, names = FALSE)
    hasil$Kategori <- ifelse(is.na(hasil$Volatilitas_Harian),
        NA_character_, ifelse(hasil$Volatilitas_Harian <= batas[1],
            "Rendah", ifelse(hasil$Volatilitas_Harian <= batas[2],
                "Sedang", "Tinggi")))
    hasil$Volatilitas_Harian <- round(hasil$Volatilitas_Harian,
        4)
    hasil$Volatilitas_Tahunan <- round(hasil$Volatilitas_Tahunan,
        4)
    hasil
}
