#' Analyze Food Price Directional Synchronization
#'
#' @description
#' Measures the synchronization of price movements across
#' food commodities for each observation date. Classifies
#' individual price movements as increasing, decreasing,
#' or unchanged, then calculates a synchronization index
#' and identifies the dominant direction of movement.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are converted to numeric, and non-finite,
#'   missing, or non-positive values are treated as missing.
#'
#' @return A data.frame containing synchronization statistics
#'   for each date, with the following columns:
#'   \describe{
#'     \item{Tanggal}{The observation date.}
#'     \item{Jumlah_Komoditas_Valid}{The number of commodities
#'       with valid directional movements.}
#'     \item{Jumlah_Naik}{The number of commodities whose prices
#'       increased from the previous observation.}
#'     \item{Jumlah_Turun}{The number of commodities whose prices
#'       decreased from the previous observation.}
#'     \item{Jumlah_Tetap}{The number of commodities whose prices
#'       remained unchanged from the previous observation.}
#'     \item{Indeks_Sinkronisasi}{The synchronization index,
#'       calculated from the difference between increasing and
#'       decreasing movements relative to all changing prices.}
#'     \item{Arah_Dominan}{The dominant direction of price
#'       movements: "Naik", "Turun", or "Seimbang".}
#'   }
#'
#' @details
#' For each date, the synchronization index is calculated as
#' abs(number of increases - number of decreases) divided by
#' the total number of increasing and decreasing movements,
#' multiplied by 100. If valid movements exist but all prices
#' remain unchanged, the index is set to zero. If no valid
#' movements are available, the index remains NA.
#'
#' The total number of commodity price columns is stored
#' as the "jumlah_komoditas" attribute of the returned
#' data.frame.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date("2023-01-01") + 0:3,
#'   Beras = c(100, 110, 105, 105),
#'   Gula = c(14000, 13900, 14200, 14300),
#'   Minyak = c(15000, 15100, 15100, 14900)
#' )
#' hasil <- pangan_sync(data)
#' hasil
#' attr(hasil, "jumlah_komoditas")
pangan_sync <-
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
    nama_komoditas <- names(data)[-1]
    jumlah_komoditas <- length(nama_komoditas)
    matriks_arah <- sapply(nama_komoditas, function(nama) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        x[!is.finite(x) | is.na(x) | x <= 0] <- NA_real_
        sebelumnya <- c(NA_real_, utils::head(x, -1))
        arah <- rep(NA_real_, length(x))
        valid <- !is.na(x) & !is.na(sebelumnya)
        arah[valid & x > sebelumnya] <- 1
        arah[valid & x < sebelumnya] <- -1
        arah[valid & x == sebelumnya] <- 0
        arah
    })
    if (is.null(dim(matriks_arah))) {
        matriks_arah <- matrix(matriks_arah, ncol = 1)
    }
    naik <- rowSums(matriks_arah == 1, na.rm = TRUE)
    turun <- rowSums(matriks_arah == -1, na.rm = TRUE)
    tetap <- rowSums(matriks_arah == 0, na.rm = TRUE)
    valid <- naik + turun + tetap
    bergerak <- naik + turun
    indeks_sinkronisasi <- rep(NA_real_, length(tanggal))
    ada_perubahan <- bergerak > 0
    indeks_sinkronisasi[ada_perubahan] <- abs(naik[ada_perubahan] -
        turun[ada_perubahan])/bergerak[ada_perubahan] * 100
    indeks_sinkronisasi[valid > 0 & bergerak == 0] <- 0
    arah_dominan <- rep(NA_character_, length(tanggal))
    arah_dominan[bergerak > 0 & naik > turun] <- "Naik"
    arah_dominan[bergerak > 0 & turun > naik] <- "Turun"
    arah_dominan[bergerak > 0 & naik == turun] <- "Seimbang"
    hasil <- data.frame(Tanggal = tanggal, Jumlah_Komoditas_Valid = valid,
        Jumlah_Naik = naik, Jumlah_Turun = turun, Jumlah_Tetap = tetap,
        Indeks_Sinkronisasi = indeks_sinkronisasi, Arah_Dominan = arah_dominan)
    attr(hasil, "jumlah_komoditas") <- jumlah_komoditas
    hasil
}
