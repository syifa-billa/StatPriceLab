#' Analyze Food Price Data Gap Duration
#'
#' @description
#' Identifies episodes of missing or invalid commodity price
#' data and calculates the duration of each episode in terms
#' of the number of consecutive observations.
#'
#' @param data A data.frame containing a date column as the
#'   first column and at least one commodity price column.
#'   Price values are considered valid if they are finite,
#'   non-missing, and greater than zero. Other values are
#'   treated as gaps.
#'
#' @return A data.frame containing one row for each gap episode,
#'   with the following columns:
#'   \describe{
#'     \item{Komoditas}{The commodity name.}
#'     \item{Nomor_Episode}{The sequential episode number for
#'       each commodity.}
#'     \item{Posisi_Mulai}{The observation index where the gap
#'       begins.}
#'     \item{Posisi_Selesai}{The observation index where the gap
#'       ends.}
#'     \item{Tanggal_Mulai}{The date when the gap begins.}
#'     \item{Tanggal_Selesai}{The date when the gap ends.}
#'     \item{Durasi_Pengamatan}{The number of consecutive
#'       observations in the gap episode.}
#'   }
#'
#' @details
#' A gap episode is a consecutive sequence of observations
#' with missing, non-finite, or non-positive price values.
#' The duration is measured in observations, not calendar days.
#' If no gaps are found, an empty data.frame with the expected
#' columns is returned.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-01", "2023-01-02",
#'                       "2023-01-03", "2023-01-04",
#'                       "2023-01-05")),
#'   Beras = c(100, NA, NA, 105, 110),
#'   Gula = c(14000, 14100, NA, NA, 14300)
#' )
#' pangan_gap_duration(data)
pangan_gap_duration <-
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
    daftar_hasil <- list()
    for (nama in names(data)[-1]) {
        x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
        valid <- is.finite(x) & !is.na(x) & x > 0
        gap <- !valid
        if (!any(gap))
            next
        kelompok <- rle(gap)
        akhir_kelompok <- cumsum(kelompok$lengths)
        awal_kelompok <- akhir_kelompok - kelompok$lengths +
            1
        indeks_gap <- which(kelompok$values)
        for (nomor in seq_along(indeks_gap)) {
            k <- indeks_gap[nomor]
            awal <- awal_kelompok[k]
            akhir <- akhir_kelompok[k]
            daftar_hasil[[length(daftar_hasil) + 1]] <- data.frame(Komoditas = nama,
                Nomor_Episode = nomor, Posisi_Mulai = awal, Posisi_Selesai = akhir,
                Tanggal_Mulai = tanggal[awal], Tanggal_Selesai = tanggal[akhir],
                Durasi_Pengamatan = akhir - awal + 1)
        }
    }
    if (length(daftar_hasil) == 0) {
        return(data.frame(Komoditas = character(), Nomor_Episode = integer(),
            Posisi_Mulai = integer(), Posisi_Selesai = integer(),
            Tanggal_Mulai = as.Date(character()), Tanggal_Selesai = as.Date(character()),
            Durasi_Pengamatan = integer()))
    }
    hasil <- do.call(rbind, daftar_hasil)
    rownames(hasil) <- NULL
    hasil
}
