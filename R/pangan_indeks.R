#' Calculate Food Price Indices
#'
#' @description
#' Calculates a price index for each commodity relative to
#' a common base date. The price on the base date is assigned
#' an index value of 100, and subsequent prices are expressed
#' relative to that base price.
#'
#' @param data A data.frame containing a date column as its
#'   first column and at least one commodity price column.
#'   Dates must be valid and unique. Price values are converted
#'   to numeric, and non-finite, missing, or non-positive values
#'   are treated as missing.
#' @param tanggal_dasar An optional base date supplied as a
#'   Date object or a value convertible to Date. It must be a
#'   single valid date present in the data. If NULL, the earliest
#'   date in the data is used as the base date.
#'
#' @return A list containing two data frames:
#'   \describe{
#'     \item{detail}{Detailed price index data, including
#'       Tanggal, Komoditas, Harga, Tanggal_Dasar,
#'       Harga_Dasar, and Indeks_Harga.}
#'     \item{ringkasan}{Summary statistics for each commodity,
#'       including Komoditas, Tanggal_Dasar, Harga_Dasar,
#'       Indeks_Terakhir, Indeks_Minimum, Indeks_Maksimum,
#'       and Tanggal_Puncak.}
#'   }
#'
#' @details
#' The price index is calculated as:
#' Indeks_Harga = (Harga / Harga_Dasar) * 100.
#' The data are sorted chronologically before calculations.
#' If a commodity has no valid price on the base date, a warning
#' is issued and its price index values are returned as NA.
#' Summary statistics are calculated from finite index values.
#'
#' @export
#'
#' @examples
#' data <- data.frame(
#'   Tanggal = as.Date(c("2023-01-03", "2023-01-01",
#'                       "2023-01-02")),
#'   Beras = c(110, 100, 105),
#'   Gula = c(14200, 14000, 14100)
#' )
#' hasil <- pangan_indeks(data)
#' hasil$detail
#' hasil$ringkasan
pangan_indeks <- function(data, tanggal_dasar = NULL) {
  data <- as.data.frame(data)

  if (ncol(data) < 2) {
    stop("Data harus berisi kolom tanggal dan minimal satu kolom harga.")
  }

  tanggal <- data[[1]]

  if (!inherits(tanggal, "Date")) {
    tanggal <- as.Date(tanggal)
  }

  if (anyNA(tanggal)) {
    stop("Kolom tanggal mengandung tanggal yang tidak valid.")
  }

  if (anyDuplicated(tanggal)) {
    stop("Kolom tanggal tidak boleh mengandung tanggal duplikat.")
  }

  # Urutkan data secara kronologis
  urutan <- order(tanggal)
  data <- data[urutan, , drop = FALSE]
  tanggal <- tanggal[urutan]

  nama_komoditas <- names(data)[-1]

  # Tentukan satu tanggal dasar untuk semua komoditas
  if (is.null(tanggal_dasar)) {
    indeks_dasar <- 1L
    tanggal_dasar_aktual <- tanggal[indeks_dasar]
  } else {
    tanggal_dasar <- as.Date(tanggal_dasar)

    if (length(tanggal_dasar) != 1L || is.na(tanggal_dasar)) {
      stop("'tanggal_dasar' harus berupa satu tanggal yang valid.")
    }

    indeks_dasar <- match(tanggal_dasar, tanggal)

    if (is.na(indeks_dasar)) {
      stop("'tanggal_dasar' tidak ditemukan dalam data.")
    }

    tanggal_dasar_aktual <- tanggal_dasar
  }

  daftar_indeks <- lapply(nama_komoditas, function(nama) {
    x <- suppressWarnings(as.numeric(as.character(data[[nama]])))
    x[!is.finite(x) | x <= 0] <- NA_real_

    harga_dasar <- x[indeks_dasar]

    if (is.na(harga_dasar)) {
      warning(
        paste(
          "Harga dasar tidak tersedia untuk komoditas",
          nama,
          "pada tanggal",
          tanggal_dasar_aktual,
          "- indeks komoditas ini akan NA."
        ),
        call. = FALSE
      )
    }

    nilai_indeks <- rep(NA_real_, length(x))

    if (!is.na(harga_dasar)) {
      valid <- !is.na(x)
      nilai_indeks[valid] <- x[valid] / harga_dasar * 100
    }

    data.frame(
      Tanggal = tanggal,
      Komoditas = nama,
      Harga = x,
      Tanggal_Dasar = rep(tanggal_dasar_aktual, length(x)),
      Harga_Dasar = rep(harga_dasar, length(x)),
      Indeks_Harga = nilai_indeks
    )
  })

  detail <- do.call(rbind, daftar_indeks)
  rownames(detail) <- NULL

  ringkasan <- lapply(nama_komoditas, function(nama) {
    bagian <- detail[detail$Komoditas == nama, , drop = FALSE]
    valid <- which(is.finite(bagian$Indeks_Harga))

    if (length(valid) == 0L) {
      indeks_terakhir <- NA_real_
      indeks_minimum <- NA_real_
      indeks_maksimum <- NA_real_
      tanggal_puncak <- as.Date(NA)
    } else {
      nilai <- bagian$Indeks_Harga[valid]
      indeks_terakhir <- nilai[length(nilai)]
      indeks_minimum <- min(nilai)
      indeks_maksimum <- max(nilai)
      tanggal_puncak <- bagian$Tanggal[
        valid[which.max(nilai)]
      ]
    }

    data.frame(
      Komoditas = nama,
      Tanggal_Dasar = tanggal_dasar_aktual,
      Harga_Dasar = bagian$Harga_Dasar[1],
      Indeks_Terakhir = indeks_terakhir,
      Indeks_Minimum = indeks_minimum,
      Indeks_Maksimum = indeks_maksimum,
      Tanggal_Puncak = tanggal_puncak
    )
  })

  list(
    detail = detail,
    ringkasan = do.call(rbind, ringkasan)
  )
}
