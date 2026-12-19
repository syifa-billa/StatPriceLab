#' Analyze Food Price Changes
#'
#' @description
#' Calculates absolute and percentage changes in food prices
#' between consecutive observations for each commodity.
#' Classifies price movements as increasing, decreasing,
#' or unchanged, and provides summary statistics.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values must be positive numeric values to be
#'   included in the calculations.
#'
#' @return A list containing two data frames:
#'   \describe{
#'     \item{detail}{Detailed price changes for each commodity,
#'       including Tanggal, Komoditas, Harga,
#'       Harga_Sebelumnya, Perubahan, Perubahan_Persen,
#'       and Arah.}
#'     \item{ringkasan}{Summary statistics for each commodity,
#'       including Komoditas, Jumlah_Perubahan_Valid,
#'       Jumlah_Naik, Jumlah_Turun, Jumlah_Tetap,
#'       and Rata_Rata_Perubahan_Persen.}
#'   }
#'
#' @details
#' The percentage change is calculated relative to the
#' previous valid price. Non-finite, missing, and
#' non-positive price values are treated as missing.
#' The first observation has no previous price and therefore
#' has no calculated change.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03", "2023-01-04")),
#'   Beras = c(100, 110, 105, 105),
#'   Gula = c(14000, 14200, 14100, 14300)
#' )
#' hasil <- pangan_change(data)
#' hasil$detail
#' hasil$ringkasan
pangan_change <-
function (data)
{
    data <- as.data.frame(data)
    if (ncol(data) < 2) {
        stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
    }
    tanggal <- data[[1]]
    if (!inherits(tanggal, "Date")) {
        tanggal <- as.Date(tanggal)
    }
    daftar_detail <- list()
    daftar_ringkasan <- list()
    for (nama in names(data)[-1]) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        harga_sebelumnya <- c(NA_real_, utils::head(x, -1))
        valid <- !is.na(x) & !is.na(harga_sebelumnya)
        perubahan <- rep(NA_real_, length(x))
        perubahan_persen <- rep(NA_real_, length(x))
        perubahan[valid] <- x[valid] - harga_sebelumnya[valid]
        perubahan_persen[valid] <- (x[valid] - harga_sebelumnya[valid])/harga_sebelumnya[valid] *
            100
        arah <- rep(NA_character_, length(x))
        arah[valid & perubahan > 0] <- "Naik"
        arah[valid & perubahan < 0] <- "Turun"
        arah[valid & perubahan == 0] <- "Tetap"
        daftar_detail[[nama]] <- data.frame(Tanggal = tanggal,
            Komoditas = nama, Harga = x, Harga_Sebelumnya = harga_sebelumnya,
            Perubahan = perubahan, Perubahan_Persen = perubahan_persen,
            Arah = arah)
        daftar_ringkasan[[nama]] <- data.frame(Komoditas = nama,
            Jumlah_Perubahan_Valid = sum(valid), Jumlah_Naik = sum(arah ==
                "Naik", na.rm = TRUE), Jumlah_Turun = sum(arah ==
                "Turun", na.rm = TRUE), Jumlah_Tetap = sum(arah ==
                "Tetap", na.rm = TRUE), Rata_Rata_Perubahan_Persen = if (any(valid))
                mean(perubahan_persen[valid])
            else NA_real_)
    }
    list(detail = do.call(rbind, daftar_detail), ringkasan = do.call(rbind,
        daftar_ringkasan))
}
