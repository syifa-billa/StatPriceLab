#' Calculate Food Price Momentum
#'
#' @description
#' Calculates the percentage change in food prices over a
#' specified number of observations to measure price momentum.
#' Provides detailed momentum values for each commodity and
#' summary statistics.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are converted to numeric, and non-finite,
#'   missing, or non-positive values are treated as missing.
#' @param periode A positive integer specifying the number of
#'   observations between the current price and the comparison
#'   price. Defaults to 30.
#'
#' @return A list containing two data frames:
#'   \describe{
#'     \item{detail}{Detailed momentum data with columns
#'       Tanggal, Komoditas, Harga_Saat_Ini,
#'       Harga_Sebelumnya, and Momentum_Persen.}
#'     \item{ringkasan}{Summary statistics for each commodity,
#'       including Komoditas, Jumlah_Momentum_Valid,
#'       Momentum_Rata_Rata, and Momentum_Terakhir.}
#'   }
#'
#' @details
#' Momentum is calculated as:
#' (current price - comparison price) / comparison price * 100.
#' The comparison price is taken from the observation
#' `periode` positions earlier. Momentum cannot be calculated
#' when either price is missing or invalid. The summary reports
#' the average and most recent valid momentum for each commodity.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date("2023-01-01") + 0:4,
#'   Beras = c(100, 102, 105, 103, 110),
#'   Gula = c(14000, 14100, 14300, 14200, 14500)
#' )
#' hasil <- pangan_momentum(data, periode = 2)
#' hasil$detail
#' hasil$ringkasan
pangan_momentum <-
function (data, periode = 30)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    if (length(periode) != 1 || !is.numeric(periode) || !is.finite(periode) ||
        periode < 1 || periode != as.integer(periode)) {
        stop("'periode' harus berupa satu bilangan bulat positif.")
    }
    tanggal <- data[[1]]
    if (!inherits(tanggal, "Date")) {
        tanggal <- as.Date(tanggal)
    }
    daftar_hasil <- lapply(names(data)[-1], function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        harga_lalu <- rep(NA_real_, length(x))
        if (length(x) > periode) {
            harga_lalu[(periode + 1):length(x)] <- x[seq_len(length(x) -
                periode)]
        }
        valid <- !is.na(x) & !is.na(harga_lalu)
        momentum <- rep(NA_real_, length(x))
        momentum[valid] <- (x[valid] - harga_lalu[valid])/harga_lalu[valid] *
            100
        data.frame(Tanggal = tanggal, Komoditas = nama, Harga_Saat_Ini = x,
            Harga_Sebelumnya = harga_lalu, Momentum_Persen = momentum)
    })
    hasil <- do.call(rbind, daftar_hasil)
    rownames(hasil) <- NULL
    ringkasan <- lapply(names(data)[-1], function(nama) {
        bagian <- hasil[hasil$Komoditas == nama, ]
        nilai <- bagian$Momentum_Persen
        valid <- !is.na(nilai)
        data.frame(Komoditas = nama, Jumlah_Momentum_Valid = sum(valid),
            Momentum_Rata_Rata = if (any(valid))
                mean(nilai[valid])
            else NA_real_, Momentum_Terakhir = if (any(valid)) {
                nilai[max(which(valid))]
            }
            else {
                NA_real_
            })
    })
    list(detail = hasil, ringkasan = do.call(rbind, ringkasan))
}
