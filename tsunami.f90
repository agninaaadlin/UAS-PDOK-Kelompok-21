
! =====================================================================
! PERHITUNGAN WAKTU TEMPUH TSUNAMI DARI SUMBER GEMPA KE PANTAI
! TRANSEK 1 DIMENSI BERDASARKAN DATA BATIMETRI
! =====================================================================

PROGRAM TSUNAMI
    IMPLICIT NONE

    ! 1. DEKLARASI VARIABEL
    INTEGER, PARAMETER :: maksTitik = 500
    INTEGER :: jumlahTitik, i

    REAL :: jarak(maksTitik), kedalaman(maksTitik)
    REAL :: cepat(maksTitik)
    REAL :: waktuSeg(maksTitik), waktuKum(maksTitik)

    REAL, EXTERNAL :: kecepatanGelombang

    REAL :: totalJarak, waktuTiba, kecRata
    REAL :: cMaks, cMin, dMaks

    CHARACTER(LEN=60) :: namaFileData
    CHARACTER(LEN=60) :: namaFileHasil
    CHARACTER(LEN=60) :: kategori

    namaFileData = 'data_uas.txt'
    namaFileHasil = 'hasil_tsunami.dat'

    ! 2. MEMBACA DATA TRANSEK
    CALL bacaData(namaFileData, jumlahTitik, jarak, &
                  kedalaman, maksTitik)

    ! 3. MENGHITUNG KECEPATAN GELOMBANG
    DO i = 1, jumlahTitik
        cepat(i) = kecepatanGelombang(kedalaman(i))
    ENDDO

    ! 4. MENGHITUNG WAKTU TEMPUH
    CALL hitungWaktu(jumlahTitik, jarak, kedalaman, &
                     waktuSeg, waktuKum)

    ! 5. MENGHITUNG STATISTIK RINGKASAN
    totalJarak = jarak(jumlahTitik) - jarak(1)
    waktuTiba = waktuKum(jumlahTitik)

    kecRata = (totalJarak * 1000.0) / &
              (waktuTiba * 60.0) * 3.6

    cMaks = cepat(1)
    cMin = cepat(1)
    dMaks = kedalaman(1)

    DO i = 2, jumlahTitik

        IF (cepat(i) .GT. cMaks) THEN
            cMaks = cepat(i)
        ENDIF

        IF (cepat(i) .LT. cMin) THEN
            cMin = cepat(i)
        ENDIF

        IF (kedalaman(i) .GT. dMaks) THEN
            dMaks = kedalaman(i)
        ENDIF

    ENDDO

    ! 6. MENENTUKAN KATEGORI WAKTU TIBA
    CALL tentukanKategori(waktuTiba, kategori)

    ! 7. MENAMPILKAN HASIL PERHITUNGAN
    CALL tampilkanHasil(jumlahTitik, jarak, kedalaman, &
                        cepat, waktuSeg, waktuKum)

    WRITE(*,*)
    WRITE(*,'(A)') 'RINGKASAN HASIL PERHITUNGAN'
    WRITE(*,'(A)') REPEAT('-', 67)

    WRITE(*,'(A,I6)') 'Jumlah titik transek        : ', jumlahTitik
    WRITE(*,'(A,F10.1,A)') 'Panjang transek             : ', totalJarak, ' km'
    WRITE(*,'(A,F10.1,A)') 'Kedalaman maksimum          : ', dMaks, ' m'
    WRITE(*,'(A,F10.1,A)') 'Kecepatan maksimum          : ', cMaks*3.6, ' km/jam'
    WRITE(*,'(A,F10.1,A)') 'Kecepatan minimum           : ', cMin*3.6, ' km/jam'
    WRITE(*,'(A,F10.1,A)') 'Kecepatan rata-rata         : ', kecRata, ' km/jam'
    WRITE(*,'(A,F10.2,A)') 'Waktu tiba tsunami (ETA)    : ', waktuTiba, ' menit'
    WRITE(*,'(A,A)') 'Kategori                    : ', TRIM(kategori)

    WRITE(*,'(A)') REPEAT('=', 67)

    ! 8. MENYIMPAN HASIL KE FILE
    CALL simpanHasil(namaFileHasil, jumlahTitik, jarak, &
                     kedalaman, cepat, waktuSeg, waktuKum)

    WRITE(*,'(A)') 'Hasil disimpan ke hasil_tsunami.dat'

END PROGRAM TSUNAMI


! =====================================================================
! FUNCTION: MENGHITUNG KECEPATAN GELOMBANG TSUNAMI
! c = akar (g * d)
! =====================================================================

FUNCTION kecepatanGelombang(d)
    IMPLICIT NONE

    REAL :: kecepatanGelombang
    REAL :: d, dPakai

    REAL, PARAMETER :: gravitasi = 9.81

    dPakai = d

    IF (dPakai .LT. 1.0) THEN
        dPakai = 1.0
    ENDIF

    kecepatanGelombang = (gravitasi * dPakai)**0.5

END FUNCTION kecepatanGelombang


! =====================================================================
! SUBROUTINE: MEMBACA DATA TRANSEK
! =====================================================================

SUBROUTINE bacaData(namaFile, jumlahTitik, jarak, &
                    kedalaman, maksTitik)

    IMPLICIT NONE

    CHARACTER*(*) :: namaFile

    INTEGER :: jumlahTitik, k, ios, maksTitik

    REAL :: jarak(*), kedalaman(*)

    OPEN(UNIT=10, FILE=namaFile, STATUS='OLD', IOSTAT=ios)

    IF (ios .NE. 0) THEN
        WRITE(*,*) 'ERROR: File data tidak ditemukan: ', TRIM(namaFile)
        STOP
    ENDIF

    READ(10,*,IOSTAT=ios) jumlahTitik

    IF (ios .NE. 0 .OR. jumlahTitik .LT. 2 .OR. &
        jumlahTitik .GT. maksTitik) THEN
        WRITE(*,*) 'ERROR: Jumlah titik pada file data tidak valid.'
        CLOSE(10)
        STOP
    ENDIF

    DO k = 1, jumlahTitik

        READ(10,*,IOSTAT=ios) jarak(k), kedalaman(k)

        IF (ios .NE. 0) THEN
            WRITE(*,*) 'ERROR: Data titik tidak lengkap.'
            CLOSE(10)
            STOP
        ENDIF

    ENDDO

    CLOSE(10)

END SUBROUTINE bacaData


! =====================================================================
! SUBROUTINE: MENGHITUNG WAKTU TEMPUH TIAP SEGMEN
! =====================================================================

SUBROUTINE hitungWaktu(jumlahTitik, jarak, kedalaman, &
                       waktuSeg, waktuKum)

    IMPLICIT NONE

    INTEGER :: jumlahTitik, k

    REAL :: jarak(jumlahTitik), kedalaman(jumlahTitik)
    REAL :: waktuSeg(jumlahTitik), waktuKum(jumlahTitik)

    REAL, EXTERNAL :: kecepatanGelombang

    REAL :: dx, dRata, cSeg

    waktuSeg(1) = 0.0
    waktuKum(1) = 0.0

    DO k = 1, jumlahTitik - 1

        dx = (jarak(k+1) - jarak(k)) * 1000.0

        dRata = 0.5 * (kedalaman(k) + kedalaman(k+1))

        cSeg = kecepatanGelombang(dRata)

        waktuSeg(k+1) = (dx / cSeg) / 60.0

        waktuKum(k+1) = waktuKum(k) + waktuSeg(k+1)

    ENDDO

END SUBROUTINE hitungWaktu


! =====================================================================
! SUBROUTINE: MENENTUKAN KATEGORI WAKTU TIBA TSUNAMI
! =====================================================================

SUBROUTINE tentukanKategori(waktuTiba, kategori)

    IMPLICIT NONE

    REAL :: waktuTiba
    CHARACTER*(*) :: kategori

    IF (waktuTiba .LT. 30.0) THEN

        kategori = 'BAHAYA TINGGI (waktu evakuasi sangat singkat)'

    ELSE IF (waktuTiba .LE. 60.0) THEN

        kategori = 'WASPADA (waktu evakuasi terbatas)'

    ELSE

        kategori = 'RELATIF AMAN (waktu evakuasi cukup)'

    ENDIF

END SUBROUTINE tentukanKategori


! =====================================================================
! SUBROUTINE: MENAMPILKAN TABEL HASIL
! =====================================================================

SUBROUTINE tampilkanHasil(jumlahTitik, jarak, kedalaman, &
                          cepat, waktuSeg, waktuKum)

    IMPLICIT NONE

    INTEGER :: jumlahTitik, k

    REAL :: jarak(jumlahTitik), kedalaman(jumlahTitik)
    REAL :: cepat(jumlahTitik)
    REAL :: waktuSeg(jumlahTitik), waktuKum(jumlahTitik)

    WRITE(*,'(A)') REPEAT('=', 67)

    WRITE(*,'(A)') &
    ' PERHITUNGAN WAKTU TEMPUH TSUNAMI (TRANSEK 1 DIMENSI)'

    WRITE(*,'(A)') REPEAT('=', 67)

    WRITE(*,'(A10,A13,A9,A11,A12,A12)') &
    'Jarak(km)', 'Kedalaman(m)', 'c(m/s)', &
    'c(km/jam)', 't.seg(mnt)', 't.kum(mnt)'

    WRITE(*,'(A)') REPEAT('-', 67)

    DO k = 1, jumlahTitik

        WRITE(*,'(F10.1,F13.1,F9.1,F11.1,F12.2,F12.2)') &
        jarak(k), kedalaman(k), cepat(k), &
        cepat(k)*3.6, waktuSeg(k), waktuKum(k)

    ENDDO

    WRITE(*,'(A)') REPEAT('-', 67)

END SUBROUTINE tampilkanHasil


! =====================================================================
! SUBROUTINE: MENYIMPAN HASIL KE FILE OUTPUT
! =====================================================================

SUBROUTINE simpanHasil(namaFile, jumlahTitik, jarak, &
                       kedalaman, cepat, waktuSeg, waktuKum)

    IMPLICIT NONE

    CHARACTER*(*) :: namaFile

    INTEGER :: jumlahTitik, k, ios

    REAL :: jarak(jumlahTitik), kedalaman(jumlahTitik)
    REAL :: cepat(jumlahTitik)
    REAL :: waktuSeg(jumlahTitik), waktuKum(jumlahTitik)

    OPEN(UNIT=20, FILE=namaFile, STATUS='UNKNOWN', &
         IOSTAT=ios)

    IF (ios .NE. 0) THEN
        WRITE(*,*) 'ERROR: File output tidak dapat dibuat.'
        RETURN
    ENDIF

    WRITE(20,'(A)') &
    '# Jarak(km) Kedalaman(m) c(m/s) t_segmen(menit) t_kumulatif(menit)'

    DO k = 1, jumlahTitik

        WRITE(20,'(F10.1,F12.1,F9.1,F14.2,F14.2)') &
        jarak(k), kedalaman(k), cepat(k), &
        waktuSeg(k), waktuKum(k)

    ENDDO

    CLOSE(20)

END SUBROUTINE simpanHasil
