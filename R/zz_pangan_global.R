pangan_anomali <-
function(data, ambang = 3) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Objek data harus berupa data.frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) < 3) {
    stop("Data harus memiliki minimal tiga pengamatan.")
  }

  if (!is.numeric(ambang) || length(ambang) != 1 ||
      !is.finite(ambang) || ambang <= 0) {
    stop("ambang harus berupa satu angka positif yang valid.")
  }

  # 2. Mengambil tanggal dan kolom harga
  tanggal <- data[[1]]
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  # 3. Mendeteksi anomali setiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(harga[[j]])))
    )

    # Harga tidak valid diperlakukan sebagai NA
    nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_

    harga_sebelumnya <- c(NA_real_, head(nilai, -1))

    perubahan_persen <- ifelse(
      !is.na(harga_sebelumnya) &
        harga_sebelumnya > 0 &
        !is.na(nilai),
      (nilai - harga_sebelumnya) / harga_sebelumnya * 100,
      NA_real_
    )

    valid <- is.finite(perubahan_persen)
    x <- perubahan_persen[valid]

    # Z-score dihitung dari distribusi perubahan persentase
    rata_rata <- if (length(x) > 0) mean(x) else NA_real_
    simpangan_baku <- if (length(x) >= 2) sd(x) else NA_real_

    z_score <- rep(NA_real_, length(perubahan_persen))

    if (is.finite(simpangan_baku) && simpangan_baku > 0) {
      z_score[valid] <- (
        perubahan_persen[valid] - rata_rata
      ) / simpangan_baku
    }

    # Menentukan anomali berdasarkan ambang absolut Z-score
    status_anomali <- rep("Normal", length(nilai))
    status_anomali[!valid] <- NA_character_

    status_anomali[
      valid & !is.na(z_score) & z_score >= ambang
    ] <- "Spike"

    status_anomali[
      valid & !is.na(z_score) & z_score <= -ambang
    ] <- "Drop"

    # Jika simpangan baku nol, tidak ada anomali yang terdeteksi
    status_anomali[
      valid & (is.na(z_score))
    ] <- "Normal"

    data.frame(
      Tanggal = as.character(tanggal),
      Komoditas = nama_komoditas[j],
      Harga_Sebelumnya = harga_sebelumnya,
      Harga = nilai,
      Perubahan_Persen = perubahan_persen,
      Z_Score = z_score,
      Status_Anomali = status_anomali,
      stringsAsFactors = FALSE
    )
  })

  # 4. Menggabungkan hasil
  hasil_detail <- do.call(rbind, hasil_list)
  rownames(hasil_detail) <- NULL

  # 5. Mengambil hanya baris yang terdeteksi sebagai anomali
  hasil_anomali <- hasil_detail[
    hasil_detail$Status_Anomali %in% c("Spike", "Drop"),
    ,
    drop = FALSE
  ]

  # 6. Membuat ringkasan per komoditas
  hasil_ringkasan <- do.call(
    rbind,
    lapply(nama_komoditas, function(nama) {

      d <- hasil_detail[
        hasil_detail$Komoditas == nama,
        ,
        drop = FALSE
      ]

      anomali <- d[
        d$Status_Anomali %in% c("Spike", "Drop"),
        ,
        drop = FALSE
      ]

      data.frame(
        Komoditas = nama,
        Jumlah_Anomali = nrow(anomali),
        Jumlah_Spike = sum(
          anomali$Status_Anomali == "Spike",
          na.rm = TRUE
        ),
        Jumlah_Drop = sum(
          anomali$Status_Anomali == "Drop",
          na.rm = TRUE
        ),
        Perubahan_Persen_Maksimum = if (
          any(is.finite(d$Perubahan_Persen))
        ) {
          max(d$Perubahan_Persen, na.rm = TRUE)
        } else {
          NA_real_
        },
        Perubahan_Persen_Minimum = if (
          any(is.finite(d$Perubahan_Persen))
        ) {
          min(d$Perubahan_Persen, na.rm = TRUE)
        } else {
          NA_real_
        },
        stringsAsFactors = FALSE
      )
    })
  )

  rownames(hasil_ringkasan) <- NULL

  hasil_ringkasan <- hasil_ringkasan[
    order(hasil_ringkasan$Jumlah_Anomali, decreasing = TRUE),
  ]

  rownames(hasil_ringkasan) <- NULL

  # 7. Mengembalikan detail lengkap, anomali, dan ringkasan
  return(list(
    detail = hasil_detail,
    anomali = hasil_anomali,
    ringkasan = hasil_ringkasan
  ))
}
pangan_change <-
function(data) {

  # 1. Validasi data
  if (!is.data.frame(data) && !is.data.frame(as.data.frame(data))) {
    stop("Objek data harus berupa data.frame atau tibble.")
  }

  data <- as.data.frame(data)

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) < 2) {
    stop("Data harus memiliki minimal dua pengamatan.")
  }

  # 2. Mengambil kolom tanggal dan harga
  tanggal <- data[[1]]
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  # 3. Menghitung perubahan harga untuk setiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    # Mengubah harga menjadi numerik
    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(harga[[j]])))
    )

    # Harga <= 0, NA, dan nilai tidak terbatas dianggap tidak valid
    nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_

    # Perubahan nominal dan persentase antar-pengamatan
    harga_sebelumnya <- c(NA_real_, head(nilai, -1))
    perubahan_nominal <- nilai - harga_sebelumnya

    perubahan_persen <- ifelse(
      !is.na(harga_sebelumnya) &
        harga_sebelumnya > 0 &
        !is.na(nilai),
      (nilai - harga_sebelumnya) / harga_sebelumnya * 100,
      NA_real_
    )

    # Klasifikasi arah perubahan harga
    status <- ifelse(
      is.na(perubahan_nominal),
      NA_character_,
      ifelse(
        perubahan_nominal > 0, "Naik",
        ifelse(perubahan_nominal < 0, "Turun", "Tetap")
      )
    )

    perubahan_valid <- perubahan_nominal[!is.na(perubahan_nominal)]
    persen_valid <- perubahan_persen[!is.na(perubahan_persen)]

    jumlah_naik <- sum(perubahan_valid > 0)
    jumlah_turun <- sum(perubahan_valid < 0)
    jumlah_tetap <- sum(perubahan_valid == 0)

    data.frame(
      Tanggal = as.character(tanggal),
      Komoditas = nama_komoditas[j],
      Harga = nilai,
      Harga_Sebelumnya = harga_sebelumnya,
      Perubahan_Nominal = perubahan_nominal,
      Perubahan_Persen = perubahan_persen,
      Status_Perubahan = status,
      stringsAsFactors = FALSE
    ) -> detail

    # Ringkasan perubahan harga
    ringkasan <- data.frame(
      Komoditas = nama_komoditas[j],
      Jumlah_Pengamatan = length(nilai),
      Jumlah_Perubahan_Valid = length(perubahan_valid),
      Jumlah_Harga_Naik = jumlah_naik,
      Jumlah_Harga_Turun = jumlah_turun,
      Jumlah_Harga_Tetap = jumlah_tetap,
      Rata_Rata_Perubahan_Nominal = if (length(perubahan_valid) > 0) {
        mean(perubahan_valid)
      } else {
        NA_real_
      },
      Rata_Rata_Perubahan_Persen = if (length(persen_valid) > 0) {
        mean(persen_valid)
      } else {
        NA_real_
      },
      Perubahan_Nominal_Maksimum = if (length(perubahan_valid) > 0) {
        max(perubahan_valid)
      } else {
        NA_real_
      },
      Perubahan_Nominal_Minimum = if (length(perubahan_valid) > 0) {
        min(perubahan_valid)
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )

    list(detail = detail, ringkasan = ringkasan)
  })

  # 4. Menggabungkan hasil seluruh komoditas
  hasil_detail <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$detail)
  )

  hasil_ringkasan <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$ringkasan)
  )

  rownames(hasil_detail) <- NULL
  rownames(hasil_ringkasan) <- NULL

  # 5. Mengembalikan hasil
  return(list(
    detail = hasil_detail,
    ringkasan = hasil_ringkasan
  ))
}
pangan_coverage <-
function(data) {

  # Validasi input
  if (!is.data.frame(data)) {
    stop("'data' harus berupa data.frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  # Ambil dan validasi tanggal
  tanggal <- as.Date(data[[1]])

  if (any(is.na(tanggal))) {
    stop("Kolom pertama mengandung tanggal yang tidak valid.")
  }

  # Ambil kolom harga
  harga <- data[-1]

  # Konversi harga ke numerik
  harga_num <- as.data.frame(
    lapply(harga, function(x) {
      x <- trimws(as.character(x))
      x[x %in% c("", "-", "NA", "N/A")] <- NA_character_
      nilai <- suppressWarnings(as.numeric(x))
      nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_
      nilai
    }),
    check.names = FALSE
  )

  # Hitung jumlah komoditas valid per tanggal
  total_komoditas <- ncol(harga_num)

  komoditas_valid <- rowSums(!is.na(harga_num))
  komoditas_tidak_valid <- total_komoditas - komoditas_valid

  cakupan_persen <- komoditas_valid / total_komoditas * 100

  # Kategorisasi cakupan
  status <- ifelse(
    cakupan_persen >= 95, "Sangat Baik",
    ifelse(
      cakupan_persen >= 80, "Baik",
      ifelse(cakupan_persen >= 60, "Sedang", "Rendah")
    )
  )

  # Susun hasil
  hasil <- data.frame(
    Tanggal = tanggal,
    Total_Komoditas = total_komoditas,
    Komoditas_Valid = komoditas_valid,
    Komoditas_Tidak_Valid = komoditas_tidak_valid,
    Cakupan_Persen = round(cakupan_persen, 2),
    Status_Cakupan = status
  )

  return(hasil)
}
pangan_disparitas <-
function(data) {

  if (!is.data.frame(data) || ncol(data) < 2 || nrow(data) == 0) {
    stop("data harus berupa data.frame dengan kolom tanggal dan minimal satu kolom harga.")
  }

  tanggal <- suppressWarnings(as.Date(data[[1]]))
  if (all(is.na(tanggal))) {
    tanggal <- suppressWarnings(as.Date(as.character(data[[1]])))
  }
  if (all(is.na(tanggal))) {
    stop("Kolom pertama harus berisi tanggal yang valid.")
  }

  harga <- data[, -1, drop = FALSE]

  hasil <- lapply(seq_along(harga), function(j) {
    x <- suppressWarnings(as.numeric(trimws(as.character(harga[[j]]))))
    x[!is.finite(x) | x <= 0] <- NA_real_
    valid <- x[!is.na(x)]

    if (length(valid) == 0) {
      return(data.frame(
        Komoditas = names(harga)[j],
        Jumlah_Pengamatan_Valid = 0L,
        Harga_Minimum = NA_real_,
        Tanggal_Harga_Minimum = as.Date(NA),
        Harga_Maksimum = NA_real_,
        Tanggal_Harga_Maksimum = as.Date(NA),
        Rentang_Harga = NA_real_,
        Rentang_Persen_dari_Minimum = NA_real_
      ))
    }

    i_min <- which(!is.na(x))[which.min(valid)]
    i_max <- which(!is.na(x))[which.max(valid)]
    harga_min <- min(valid)
    harga_max <- max(valid)

    data.frame(
      Komoditas = names(harga)[j],
      Jumlah_Pengamatan_Valid = length(valid),
      Harga_Minimum = harga_min,
      Tanggal_Harga_Minimum = tanggal[i_min],
      Harga_Maksimum = harga_max,
      Tanggal_Harga_Maksimum = tanggal[i_max],
      Rentang_Harga = harga_max - harga_min,
      Rentang_Persen_dari_Minimum =
        (harga_max - harga_min) / harga_min * 100
    )
  })

  hasil <- do.call(rbind, hasil)
  hasil <- hasil[order(hasil$Rentang_Persen_dari_Minimum,
                       decreasing = TRUE, na.last = TRUE), ]
  rownames(hasil) <- NULL
  hasil
}
pangan_gap <-
function(data) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Objek data harus berupa data.frame.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) == 0) {
    stop("Data tidak boleh kosong.")
  }

  # 2. Mengambil tanggal dan kolom harga
  tanggal <- data[[1]]
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  # 3. Memeriksa data hilang untuk setiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    x <- harga[[j]]

    # Mengonversi harga menjadi numerik.
    # Tanda "-" dan teks nonnumerik akan menjadi NA.
    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(x)))
    )

    # Harga dianggap hilang/tidak valid jika:
    # NA, NaN, Inf, -Inf, atau harga <= 0
    hilang <- is.na(nilai) |
      !is.finite(nilai) |
      nilai <= 0

    # Menghitung kelompok nilai hilang yang berurutan
    kelompok <- rle(hilang)
    durasi_gap <- kelompok$lengths[kelompok$values]

    jumlah_hilang <- sum(hilang)
    jumlah_valid <- sum(!hilang)

    # Posisi pengamatan yang hilang
    posisi_hilang <- which(hilang)

    # Tanggal pertama dan terakhir yang memiliki data hilang
    tanggal_awal_gap <- if (length(posisi_hilang) > 0) {
      as.character(tanggal[min(posisi_hilang)])
    } else {
      NA_character_
    }

    tanggal_akhir_gap <- if (length(posisi_hilang) > 0) {
      as.character(tanggal[max(posisi_hilang)])
    } else {
      NA_character_
    }

    data.frame(
      Komoditas = nama_komoditas[j],
      Total_Pengamatan = length(nilai),
      Data_Valid = jumlah_valid,
      Jumlah_Data_Hilang = jumlah_hilang,
      Persentase_Data_Hilang =
        jumlah_hilang / length(nilai) * 100,
      Jumlah_Rentetan_Gap = length(durasi_gap),
      Gap_Terpanjang = if (length(durasi_gap) > 0) {
        max(durasi_gap)
      } else {
        0L
      },
      Tanggal_Awal_Gap = tanggal_awal_gap,
      Tanggal_Akhir_Gap = tanggal_akhir_gap,
      stringsAsFactors = FALSE
    )
  })

  # 4. Menggabungkan hasil
  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL

  # 5. Mengurutkan berdasarkan jumlah data hilang terbanyak
  hasil <- hasil[
    order(
      hasil$Jumlah_Data_Hilang,
      hasil$Gap_Terpanjang,
      decreasing = TRUE
    ),
  ]

  rownames(hasil) <- NULL

  # 6. Mengembalikan hasil
  return(hasil)
}
pangan_gap_duration <-
function(data) {

  if (!is.data.frame(data) || ncol(data) < 2 || nrow(data) == 0) {
    stop("data harus berupa data.frame dengan kolom tanggal dan minimal satu kolom harga.")
  }

  tanggal <- suppressWarnings(as.Date(data[[1]]))
  if (all(is.na(tanggal))) {
    tanggal <- suppressWarnings(as.Date(as.character(data[[1]])))
  }
  if (all(is.na(tanggal))) {
    stop("Kolom pertama harus berisi tanggal yang valid.")
  }

  harga <- data[, -1, drop = FALSE]

  hasil_list <- lapply(seq_along(harga), function(j) {
    x <- suppressWarnings(as.numeric(trimws(as.character(harga[[j]]))))
    hilang <- !is.finite(x) | is.na(x) | x <= 0

    if (!any(hilang)) return(NULL)

    r <- rle(hilang)
    akhir_kelompok <- cumsum(r$lengths)
    awal_kelompok <- akhir_kelompok - r$lengths + 1
    indeks <- which(r$values)

    data.frame(
      Komoditas = names(harga)[j],
      Nomor_Episode = seq_along(indeks),
      Posisi_Mulai = awal_kelompok[indeks],
      Posisi_Selesai = akhir_kelompok[indeks],
      Tanggal_Mulai = tanggal[awal_kelompok[indeks]],
      Tanggal_Selesai = tanggal[akhir_kelompok[indeks]],
      Durasi_Pengamatan = r$lengths[indeks],
      stringsAsFactors = FALSE
    )
  })

  hasil_list <- Filter(Negate(is.null), hasil_list)

  if (length(hasil_list) == 0) {
    return(data.frame(
      Komoditas = character(),
      Nomor_Episode = integer(),
      Posisi_Mulai = integer(),
      Posisi_Selesai = integer(),
      Tanggal_Mulai = as.Date(character()),
      Tanggal_Selesai = as.Date(character()),
      Durasi_Pengamatan = integer()
    ))
  }

  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL
  hasil
}
pangan_indeks <-
function(data, tanggal_dasar = NULL) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Objek data harus berupa data.frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) < 1) {
    stop("Data tidak boleh kosong.")
  }

  # 2. Mengambil dan memeriksa tanggal
  tanggal <- data[[1]]

  tanggal_date <- tryCatch(
    as.Date(tanggal),
    error = function(e) {
      suppressWarnings(as.Date(as.character(tanggal)))
    }
  )

  if (all(is.na(tanggal_date))) {
    stop("Kolom pertama harus berisi tanggal yang dapat dikenali.")
  }

  if (is.null(tanggal_dasar)) {
    indeks_dasar <- which(!is.na(tanggal_date))[1]
  } else {
    tanggal_dasar_date <- tryCatch(
      as.Date(tanggal_dasar),
      error = function(e) {
        suppressWarnings(as.Date(as.character(tanggal_dasar)))
      }
    )

    if (length(tanggal_dasar_date) != 1 ||
        is.na(tanggal_dasar_date)) {
      stop("tanggal_dasar harus berupa satu tanggal yang valid.")
    }

    kandidat <- which(tanggal_date == tanggal_dasar_date)

    if (length(kandidat) == 0) {
      stop("tanggal_dasar tidak ditemukan dalam data.")
    }

    indeks_dasar <- kandidat[1]
  }

  # 3. Mengambil kolom harga komoditas
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  tanggal_dasar_aktual <- tanggal_date[indeks_dasar]

  # 4. Menghitung indeks untuk setiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(harga[[j]])))
    )

    nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_

    harga_dasar <- nilai[indeks_dasar]

    indeks_harga <- if (
      is.finite(harga_dasar) && harga_dasar > 0
    ) {
      nilai / harga_dasar * 100
    } else {
      rep(NA_real_, length(nilai))
    }

    perubahan_indeks <- indeks_harga - 100

    status <- ifelse(
      is.na(indeks_harga),
      NA_character_,
      ifelse(
        indeks_harga > 100, "Naik",
        ifelse(indeks_harga < 100, "Turun", "Tetap")
      )
    )

    detail <- data.frame(
      Tanggal = as.character(tanggal_date),
      Komoditas = nama_komoditas[j],
      Harga_Aktual = nilai,
      Tanggal_Dasar = as.character(tanggal_dasar_aktual),
      Harga_Dasar = rep(harga_dasar, length(nilai)),
      Indeks_Harga = indeks_harga,
      Perubahan_Indeks = perubahan_indeks,
      Status_Indeks = status,
      stringsAsFactors = FALSE
    )

    valid <- is.finite(indeks_harga)
    indeks_valid <- indeks_harga[valid]

    ringkasan <- data.frame(
      Komoditas = nama_komoditas[j],
      Tanggal_Dasar = as.character(tanggal_dasar_aktual),
      Harga_Dasar = harga_dasar,
      Jumlah_Indeks_Valid = length(indeks_valid),
      Indeks_Terakhir = if (any(valid)) {
        tail(indeks_harga[valid], 1)
      } else {
        NA_real_
      },
      Rata_Rata_Indeks = if (length(indeks_valid) > 0) {
        mean(indeks_valid)
      } else {
        NA_real_
      },
      Indeks_Minimum = if (length(indeks_valid) > 0) {
        min(indeks_valid)
      } else {
        NA_real_
      },
      Indeks_Maksimum = if (length(indeks_valid) > 0) {
        max(indeks_valid)
      } else {
        NA_real_
      },
      Status_Terakhir = if (any(valid)) {
        tail(status[valid], 1)
      } else {
        NA_character_
      },
      stringsAsFactors = FALSE
    )

    list(
      detail = detail,
      ringkasan = ringkasan
    )
  })

  # 5. Menggabungkan hasil semua komoditas
  hasil_detail <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$detail)
  )

  hasil_ringkasan <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$ringkasan)
  )

  rownames(hasil_detail) <- NULL
  rownames(hasil_ringkasan) <- NULL

  # 6. Mengurutkan ringkasan berdasarkan indeks terakhir
  hasil_ringkasan <- hasil_ringkasan[
    order(
      hasil_ringkasan$Indeks_Terakhir,
      decreasing = TRUE,
      na.last = TRUE
    ),
  ]

  rownames(hasil_ringkasan) <- NULL

  # 7. Mengembalikan hasil
  return(list(
    detail = hasil_detail,
    ringkasan = hasil_ringkasan
  ))
}
pangan_momentum <-
function(data, periode = 30) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Objek data harus berupa data.frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  # 2. Validasi periode sebelum digunakan dalam operasi
  if (!is.numeric(periode) ||
      length(periode) != 1 ||
      is.na(periode) ||
      !is.finite(periode) ||
      periode < 1 ||
      periode != floor(periode)) {
    stop("periode harus berupa satu bilangan bulat positif.")
  }

  if (nrow(data) <= periode) {
    stop("Jumlah baris data harus lebih besar daripada nilai periode.")
  }

  # 3. Mengambil tanggal dan harga
  tanggal <- data[[1]]
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  # 4. Menghitung momentum setiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(harga[[j]])))
    )

    nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_

    n <- length(nilai)

    harga_lalu <- c(
      rep(NA_real_, periode),
      nilai[seq_len(n - periode)]
    )

    momentum_nominal <- nilai - harga_lalu

    momentum_persen <- rep(NA_real_, n)

    valid <- !is.na(nilai) &
      !is.na(harga_lalu) &
      harga_lalu > 0

    momentum_persen[valid] <-
      (nilai[valid] - harga_lalu[valid]) /
      harga_lalu[valid] * 100

    arah <- ifelse(
      is.na(momentum_persen),
      NA_character_,
      ifelse(
        momentum_persen > 0, "Positif",
        ifelse(momentum_persen < 0, "Negatif", "Netral")
      )
    )

    detail <- data.frame(
      Tanggal = as.character(tanggal),
      Komoditas = nama_komoditas[j],
      Harga_Saat_Ini = nilai,
      Harga_Periodik_Lalu = harga_lalu,
      Momentum_Nominal = momentum_nominal,
      Momentum_Persen = momentum_persen,
      Arah_Momentum = arah,
      stringsAsFactors = FALSE
    )

    # 5. Ringkasan momentum
    indeks_valid <- which(is.finite(momentum_persen))
    momentum_valid <- momentum_persen[indeks_valid]

    # Mengambil momentum valid terakhir beserta tanggalnya
    indeks_terakhir <- if (length(indeks_valid) > 0) {
      tail(indeks_valid, 1)
    } else {
      NA_integer_
    }

    momentum_terakhir <- if (!is.na(indeks_terakhir)) {
      momentum_persen[indeks_terakhir]
    } else {
      NA_real_
    }

    tanggal_momentum_terakhir <- if (!is.na(indeks_terakhir)) {
      as.character(tanggal[indeks_terakhir])
    } else {
      NA_character_
    }

    ringkasan <- data.frame(
      Komoditas = nama_komoditas[j],
      Periode_Pengamatan = periode,
      Jumlah_Momentum_Valid = length(momentum_valid),
      Tanggal_Momentum_Terakhir = tanggal_momentum_terakhir,
      Momentum_Persen_Terakhir = momentum_terakhir,
      Rata_Rata_Momentum_Persen = if (
        length(momentum_valid) > 0
      ) {
        mean(momentum_valid)
      } else {
        NA_real_
      },
      Jumlah_Momentum_Positif = sum(momentum_valid > 0),
      Jumlah_Momentum_Negatif = sum(momentum_valid < 0),
      Jumlah_Momentum_Netral = sum(momentum_valid == 0),
      stringsAsFactors = FALSE
    )

    list(
      detail = detail,
      ringkasan = ringkasan
    )
  })

  # 6. Menggabungkan hasil semua komoditas
  hasil_detail <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$detail)
  )

  hasil_ringkasan <- do.call(
    rbind,
    lapply(hasil_list, function(x) x$ringkasan)
  )

  rownames(hasil_detail) <- NULL
  rownames(hasil_ringkasan) <- NULL

  # 7. Mengurutkan berdasarkan momentum valid terakhir
  hasil_ringkasan <- hasil_ringkasan[
    order(
      hasil_ringkasan$Momentum_Persen_Terakhir,
      decreasing = TRUE,
      na.last = TRUE
    ),
  ]

  rownames(hasil_ringkasan) <- NULL

  # 8. Mengembalikan hasil
  return(list(
    detail = hasil_detail,
    ringkasan = hasil_ringkasan
  ))
}
pangan_sync <-
function(data) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Input harus berupa data frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki satu kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) < 2) {
    stop("Data harus memiliki minimal dua baris pengamatan.")
  }

  # 2. Konversi tanggal
  tanggal <- suppressWarnings(as.Date(data[[1]]))

  if (all(is.na(tanggal))) {
    tanggal <- suppressWarnings(
      as.Date(as.character(data[[1]]))
    )
  }

  if (all(is.na(tanggal))) {
    stop("Kolom pertama harus berisi tanggal yang dapat dibaca.")
  }

  if (anyDuplicated(tanggal[!is.na(tanggal)])) {
    warning("Terdapat tanggal duplikat. Perhitungan mengikuti urutan baris data.")
  }

  # 3. Mengubah harga menjadi numerik
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  harga_numerik <- as.data.frame(
    lapply(harga, function(x) {
      nilai <- suppressWarnings(
        as.numeric(trimws(as.character(x)))
      )

      nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_
      nilai
    }),
    check.names = FALSE
  )

  names(harga_numerik) <- nama_komoditas

  # 4. Menghitung persentase perubahan terhadap baris sebelumnya
  perubahan <- as.data.frame(
    lapply(harga_numerik, function(x) {
      hasil <- rep(NA_real_, length(x))

      harga_sebelumnya <- x[-length(x)]
      harga_sekarang <- x[-1]

      valid <- !is.na(harga_sebelumnya) &
        !is.na(harga_sekarang) &
        harga_sebelumnya > 0

      perubahan_valid <- rep(NA_real_, length(harga_sekarang))
      perubahan_valid[valid] <-
        (harga_sekarang[valid] - harga_sebelumnya[valid]) /
        harga_sebelumnya[valid] * 100

      hasil[-1] <- perubahan_valid
      hasil
    }),
    check.names = FALSE
  )

  names(perubahan) <- nama_komoditas

  # 5. Ringkasan keserempakan untuk setiap tanggal
  hasil_tanggal <- lapply(seq_len(nrow(data)), function(i) {

    nilai_perubahan <- unlist(
      perubahan[i, , drop = FALSE],
      use.names = FALSE
    )

    valid <- nilai_perubahan[is.finite(nilai_perubahan)]

    jumlah_valid <- length(valid)
    jumlah_naik <- sum(valid > 0)
    jumlah_turun <- sum(valid < 0)
    jumlah_tetap <- sum(valid == 0)
    jumlah_bergerak <- jumlah_naik + jumlah_turun

    persentase_naik <- if (jumlah_valid > 0) {
      jumlah_naik / jumlah_valid * 100
    } else {
      NA_real_
    }

    persentase_turun <- if (jumlah_valid > 0) {
      jumlah_turun / jumlah_valid * 100
    } else {
      NA_real_
    }

    indeks_sinkronisasi <- if (jumlah_bergerak > 0) {
      abs(jumlah_naik - jumlah_turun) /
        jumlah_bergerak * 100
    } else {
      NA_real_
    }

    arah_dominan <- if (jumlah_valid == 0) {
      "Tidak ada data valid"
    } else if (jumlah_bergerak == 0) {
      "Tidak ada perubahan"
    } else if (jumlah_naik > jumlah_turun) {
      "Naik"
    } else if (jumlah_turun > jumlah_naik) {
      "Turun"
    } else {
      "Seimbang"
    }

    data.frame(
      Tanggal = as.character(tanggal[i]),
      Jumlah_Komoditas_Valid = jumlah_valid,
      Jumlah_Naik = jumlah_naik,
      Jumlah_Turun = jumlah_turun,
      Jumlah_Tetap = jumlah_tetap,
      Persentase_Naik = persentase_naik,
      Persentase_Turun = persentase_turun,
      Indeks_Sinkronisasi = indeks_sinkronisasi,
      Arah_Dominan = arah_dominan,
      stringsAsFactors = FALSE
    )
  })

  ringkasan_tanggal <- do.call(rbind, hasil_tanggal)
  rownames(ringkasan_tanggal) <- NULL

  # 6. Ringkasan perubahan setiap komoditas
  hasil_komoditas <- lapply(seq_along(nama_komoditas), function(j) {

    x <- perubahan[[j]]
    valid <- x[is.finite(x)]

    jumlah_valid <- length(valid)
    jumlah_naik <- sum(valid > 0)
    jumlah_turun <- sum(valid < 0)
    jumlah_tetap <- sum(valid == 0)

    data.frame(
      Komoditas = nama_komoditas[j],
      Jumlah_Perubahan_Valid = jumlah_valid,
      Jumlah_Naik = jumlah_naik,
      Jumlah_Turun = jumlah_turun,
      Jumlah_Tetap = jumlah_tetap,
      Persentase_Naik = if (jumlah_valid > 0) {
        jumlah_naik / jumlah_valid * 100
      } else {
        NA_real_
      },
      Persentase_Turun = if (jumlah_valid > 0) {
        jumlah_turun / jumlah_valid * 100
      } else {
        NA_real_
      },
      Rata_Rata_Perubahan_Persen = if (jumlah_valid > 0) {
        mean(valid)
      } else {
        NA_real_
      },
      stringsAsFactors = FALSE
    )
  })

  ringkasan_komoditas <- do.call(rbind, hasil_komoditas)
  rownames(ringkasan_komoditas) <- NULL

  # 7. Ringkasan keseluruhan periode
  indeks_valid <- ringkasan_tanggal$Indeks_Sinkronisasi[
    is.finite(ringkasan_tanggal$Indeks_Sinkronisasi)
  ]

  ringkasan_umum <- data.frame(
    Total_Periode = nrow(data),
    Periode_Dengan_Perubahan_Valid =
      sum(ringkasan_tanggal$Jumlah_Komoditas_Valid > 0),
    Rata_Rata_Indeks_Sinkronisasi =
      if (length(indeks_valid) > 0) mean(indeks_valid) else NA_real_,
    Indeks_Sinkronisasi_Maksimum =
      if (length(indeks_valid) > 0) max(indeks_valid) else NA_real_,
    Indeks_Sinkronisasi_Minimum =
      if (length(indeks_valid) > 0) min(indeks_valid) else NA_real_,
    stringsAsFactors = FALSE
  )

  # 8. Mengembalikan hasil
  return(list(
    detail_periode = ringkasan_tanggal,
    ringkasan_komoditas = ringkasan_komoditas,
    ringkasan_umum = ringkasan_umum
  ))
}
pangan_volatility <-
function(data) {

  # 1. Validasi data
  if (!is.data.frame(data)) {
    stop("Objek data harus berupa data.frame atau tibble.")
  }

  if (ncol(data) < 2) {
    stop("Data harus memiliki kolom tanggal dan minimal satu kolom komoditas.")
  }

  if (nrow(data) < 3) {
    stop("Data harus memiliki minimal tiga pengamatan.")
  }

  # 2. Mengambil kolom harga
  harga <- data[, -1, drop = FALSE]
  nama_komoditas <- names(harga)

  # 3. Menghitung volatilitas tiap komoditas
  hasil_list <- lapply(seq_along(harga), function(j) {

    # Konversi harga ke numerik
    nilai <- suppressWarnings(
      as.numeric(trimws(as.character(harga[[j]])))
    )

    # Menandai harga tidak valid sebagai NA
    nilai[!is.finite(nilai) | nilai <= 0] <- NA_real_

    # Menghitung perubahan persentase antar-pengamatan
    harga_sebelumnya <- c(NA_real_, head(nilai, -1))

    perubahan_persen <- ifelse(
      !is.na(harga_sebelumnya) &
        harga_sebelumnya > 0 &
        !is.na(nilai),
      (nilai - harga_sebelumnya) / harga_sebelumnya * 100,
      NA_real_
    )

    perubahan_valid <- perubahan_persen[
      is.finite(perubahan_persen)
    ]

    jumlah_perubahan <- length(perubahan_valid)

    # Statistik volatilitas
    rata_rata_perubahan <- if (jumlah_perubahan > 0) {
      mean(perubahan_valid)
    } else {
      NA_real_
    }

    volatilitas <- if (jumlah_perubahan >= 2) {
      sd(perubahan_valid)
    } else {
      NA_real_
    }

    rata_rata_absolut <- if (jumlah_perubahan > 0) {
      mean(abs(perubahan_valid))
    } else {
      NA_real_
    }

    volatilitas_tahunan <- if (
      jumlah_perubahan >= 2 && is.finite(volatilitas)
    ) {
      volatilitas * sqrt(252)
    } else {
      NA_real_
    }

    # Klasifikasi berdasarkan kuartil volatilitas antarkomoditas
    data.frame(
      Komoditas = nama_komoditas[j],
      Jumlah_Pengamatan = length(nilai),
      Jumlah_Perubahan_Valid = jumlah_perubahan,
      Rata_Rata_Perubahan_Persen = rata_rata_perubahan,
      Rata_Rata_Perubahan_Absolut_Persen = rata_rata_absolut,
      Volatilitas_Harga = volatilitas,
      Volatilitas_Tahunan = volatilitas_tahunan,
      stringsAsFactors = FALSE
    )
  })

  # 4. Menggabungkan seluruh hasil
  hasil <- do.call(rbind, hasil_list)
  rownames(hasil) <- NULL

  # 5. Menentukan kategori volatilitas relatif
  nilai_volatilitas <- hasil$Volatilitas_Harga
  valid <- is.finite(nilai_volatilitas)

  hasil$Kategori_Volatilitas <- NA_character_

  if (any(valid)) {
    batas <- quantile(
      nilai_volatilitas[valid],
      probs = c(1/3, 2/3),
      na.rm = TRUE,
      names = FALSE
    )

    hasil$Kategori_Volatilitas[valid] <- ifelse(
      nilai_volatilitas[valid] <= batas[1],
      "Rendah",
      ifelse(
        nilai_volatilitas[valid] <= batas[2],
        "Sedang",
        "Tinggi"
      )
    )
  }

  # 6. Mengurutkan dari volatilitas tertinggi
  hasil <- hasil[
    order(
      hasil$Volatilitas_Harga,
      decreasing = TRUE,
      na.last = TRUE
    ),
  ]

  rownames(hasil) <- NULL

  # 7. Mengembalikan hasil
  return(hasil)
}
