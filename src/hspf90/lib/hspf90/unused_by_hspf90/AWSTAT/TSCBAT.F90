!

SUBROUTINE tscbat(Wdmfl, Dsncnt, Dsn, Ndsn, Ltitle, Nci, Class, Fout, Selfg, Badval, Sdatim, &
      & Edatim, Tunits, Tstep, Dtran, Zanb, Zb, Za, Zbna, Zab, Tnum, Tsdif, Tpdif, &
      & Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, Cpcta, Cpctb, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: BUFMAX = 3660
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Dsncnt
   INTEGER, INTENT(IN) :: Nci
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN), DIMENSION(Dsncnt) :: Dsn
   INTEGER, INTENT(IN) :: Ndsn
   CHARACTER(1), INTENT(OUT), DIMENSION(80, 2) :: Ltitle
   REAL, INTENT(IN), DIMENSION(Nci) :: Class
   INTEGER, INTENT(IN) :: Fout
   INTEGER, INTENT(IN) :: Selfg
   REAL, INTENT(IN), DIMENSION(2) :: Badval
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(6) :: Edatim
   INTEGER, INTENT(IN) :: Tunits
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Dtran
   INTEGER, INTENT(OUT) :: Zanb
   INTEGER, INTENT(OUT) :: Zb
   INTEGER, INTENT(OUT) :: Za
   INTEGER, INTENT(OUT) :: Zbna
   INTEGER, INTENT(OUT) :: Zab
   INTEGER, INTENT(OUT) :: Tnum
   REAL, INTENT(OUT) :: Tsdif
   REAL, INTENT(OUT) :: Tpdif
   REAL, INTENT(OUT) :: Tsdif2
   REAL, INTENT(OUT) :: Tpdif2
   REAL, INTENT(OUT) :: Tbias
   REAL, INTENT(OUT) :: Tpbias
   REAL, INTENT(OUT) :: Stest
   INTEGER, INTENT(OUT), DIMENSION(8) :: Etot
   REAL, INTENT(OUT), DIMENSION(35) :: Cpcta
   REAL, INTENT(OUT), DIMENSION(35) :: Cpctb
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: a, b, errflg, i, i6, j, k, nbval, np, npts, qflg
   REAL, DIMENSION(35) :: bias, pbias, pdif, pdif2, sdif, sdif2, suma, sumb
   REAL :: dif, x, zero
   INTEGER, DIMENSION(35, 8) :: ematrx
   REAL, DIMENSION(7), SAVE :: errint
   INTEGER, DIMENSION(35) :: numa, numb
   INTEGER, DIMENSION(12) :: temp
   REAL, DIMENSION(BUFMAX) :: yx
   EXTERNAL ckdate, copyi, ctrstr, timadd, timdif, tscout, wdtget
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calculates flow-duration statistics and prints
   !     the flow-duration table for use in comparing 2 time series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number for input direct access file
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers for analysis
   !     NDSN   - starting dsn in array
   !     NCI    - number of class intervals
   !     CLASS  - array of class interval values
   !     FOUT   - Fortran unit number of output file
   !     SELFG  - select data sets flag, if 1 user can select data sets
   !              and values are assumed to be simulated/observed
   !     LTITLE - titles for each of two data sets
   !     BADVAL - array containing value recognized as missing for
   !              each of the time series
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TUNITS - time units
   !     TSTEP  - time step
   !     DTRAN  - transformation function
   !     ZANB   -
   !     ZB     -
   !     ZA     -
   !     ZBNA   -
   !     ZAB    -
   !     TNUM   -
   !     TSDIF  -
   !     TPDIF  -
   !     TSDIF2 -
   !     TPDIF2 -
   !     TBIAS  -
   !     TPBIAS -
   !     STEST  -
   !     ETOT   -
   !     CPCTA  -
   !     CPCTB  -
   !     RETCOD - return code

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS   + + +
   DATA errint/ -60.0, -30.0, -10.0, 0.0, 10.0, 30.0, 60.0/

   !     + + + END SPECIFICATIONS + + +

   i6 = 6

   Za = 0
   Zb = 0
   Zab = 0
   Zanb = 0
   Zbna = 0
   nbval = 0

   DO i = 1, Nci
      numa(i) = 0
      numb(i) = 0
      bias(i) = 0.0
      suma(i) = 0.0
      sumb(i) = 0.0
      sdif(i) = 0.0
      sdif2(i) = 0.0
      pdif(i) = 0.0
      pdif2(i) = 0.0
      pbias(i) = 0.0
      DO k = 1, 8
         ematrx(i, k) = 0
      END DO
   END DO

   !     ok so far
   CALL copyi(i6, Edatim, temp(7))
   Loop_1_2: DO
      !       determine number of values
      CALL copyi(i6, Sdatim, temp)
      CALL timdif(Sdatim, temp(7), Tunits, Tstep, npts)
      !         can only get BUFMAX at a time
      IF (npts > BUFMAX / 2) npts = BUFMAX / 2

      !       begin to fill plot array
      qflg = 30
      CALL wdtget(Wdmfl, Dsn(Ndsn), Tstep, Sdatim, npts, Dtran, qflg, Tunits, yx(1), Retcod)
      CALL wdtget(Wdmfl, Dsn(Ndsn + 1), Tstep, Sdatim, npts, Dtran, qflg, Tunits, yx(npts + 1), &
            & Retcod)
      IF (Retcod == 0) THEN
         !         begin loop to fill class intervals.
         zero = 1.0E-9
         DO np = 1, npts
            !           A is simulated,   B is observed
            a = np
            b = np + npts
            IF (abs(yx(a) - Badval(1)) > zero .AND. abs(yx(b) - Badval(2)) > zero) THEN
               !             both values are assumed valid
               i = Nci + 1
               Loop_3_1: DO
                  i = i - 1
                  IF (yx(a) >= Class(i) .OR. i <= 1) THEN
                     numa(i) = numa(i) + 1
                     suma(i) = suma(i) + yx(a)

                     j = Nci + 1
                     DO
                        j = j - 1
                        IF (yx(b) >= Class(j) .OR. j <= 1) THEN
                           sumb(j) = sumb(j) + yx(b)
                           numb(j) = numb(j) + 1

                           dif = yx(a) - yx(b)
                           sdif(j) = sdif(j) + abs(dif)
                           sdif2(j) = sdif2(j) + (dif)**2
                           IF (abs(yx(b)) > zero) THEN
                              pdif(j) = pdif(j) + abs(dif) / yx(b)
                              pdif2(j) = pdif2(j) + (dif / yx(b))**2
                              pbias(j) = pbias(j) + dif / yx(b)
                           END IF
                           bias(j) = bias(j) + dif

                           !             do zero event counter
                           IF (abs(yx(a)) < zero) THEN
                              Za = Za + 1
                              IF (abs(yx(b)) < zero) THEN
                                 Zb = Zb + 1
                                 Zab = Zab + 1
                              ELSE
                                 Zanb = Zanb + 1
                              END IF
                           ELSE IF (abs(yx(b)) < zero) THEN
                              Zb = Zb + 1
                              Zbna = Zbna + 1
                           END IF

                           !             compute error matrix
                           k = 0
                           x = yx(b)
                           IF (x <= 0.0) x = Class(j)
                           IF (x <= 0.0) THEN
                              x = 0.0
                           ELSE
                              x = 100.0 * dif / x
                           END IF
                           DO
                              k = k + 1
                              IF (k >= 7 .OR. x <= errint(k)) THEN
                                 ematrx(j, k) = ematrx(j, k) + 1
                                 EXIT Loop_3_1
                              END IF
                           END DO
                        END IF
                     END DO
                  END IF
               END DO Loop_3_1
            ELSE
               !             bad/missing value on simulated or(and) observed
               nbval = nbval + 1
            END IF
         END DO

         !         check adjusted start date with end date
         CALL timadd(temp, Tunits, Tstep, npts, Sdatim)
         CALL copyi(i6, temp(7), Edatim(1))
         CALL ckdate(Sdatim, Edatim, errflg)
         !         -1 =sdatim<edatim,  0=they are equal,  1=sdatim>edatim
         !         go back to get more data.
      END IF
      IF (errflg >= 0 .OR. Retcod/=0) THEN

         !     print the flow duration tables
         CALL tscout(Ltitle, Nci, Class, Fout, Selfg, Zanb, Zb, Za, Zbna, Zab, numa, ematrx, numb, &
               & nbval, sdif, sdif2, bias, suma, sumb, pdif, pdif2, pbias, Tnum, Tsdif, Tpdif, &
               & Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, Cpcta, Cpctb)
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE tscbat


SUBROUTINE tscbwd(Npts, Yx, Ltitle, Nci, Class, Fout, Selfg, Badval, Sdatim, Edatim, Tunits, &
      & Tstep, Dtran, Zanb, Zb, Za, Zbna, Zab, Tnum, Tsdif, Tpdif, Tsdif2, Tpdif2, &
      & Tbias, Tpbias, Stest, Etot, Cpcta, Cpctb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Npts
   INTEGER :: Nci
   REAL, INTENT(IN), DIMENSION(Npts * 2) :: Yx
   CHARACTER(1), DIMENSION(80, 2) :: Ltitle
   REAL, DIMENSION(Nci) :: Class
   INTEGER :: Fout
   INTEGER :: Selfg
   REAL, INTENT(IN), DIMENSION(2) :: Badval
   INTEGER, DIMENSION(6) :: Sdatim
   INTEGER, DIMENSION(6) :: Edatim
   INTEGER :: Tunits
   INTEGER :: Tstep
   INTEGER :: Dtran
   INTEGER, INTENT(INOUT) :: Zanb
   INTEGER, INTENT(INOUT) :: Zb
   INTEGER, INTENT(INOUT) :: Za
   INTEGER, INTENT(INOUT) :: Zbna
   INTEGER, INTENT(INOUT) :: Zab
   INTEGER :: Tnum
   REAL :: Tsdif
   REAL :: Tpdif
   REAL :: Tsdif2
   REAL :: Tpdif2
   REAL :: Tbias
   REAL :: Tpbias
   REAL :: Stest
   INTEGER, DIMENSION(8) :: Etot
   REAL, DIMENSION(35) :: Cpcta
   REAL, DIMENSION(35) :: Cpctb
   !
   ! Local variable declarations
   !
   INTEGER :: a, b, i, j, k, nbval, np
   REAL, DIMENSION(35) :: bias, pbias, pdif, pdif2, sdif, sdif2, suma, sumb
   REAL :: dif, x, zero
   INTEGER, DIMENSION(35, 8) :: ematrx
   REAL, DIMENSION(7), SAVE :: errint
   INTEGER, DIMENSION(35) :: numa, numb
   EXTERNAL tscout
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine calculates flow-duration statistics and prints
   !     the flow-duration table for use in comparing 2 time series,
   !     batch version with data as input argument.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NPTS   - number of data points
   !     DSNCNT - count of data sets
   !     DSN    - array of data-set numbers for analysis
   !     NDSN   - starting dsn in array
   !     NCI    - number of class intervals
   !     CLASS  - array of class interval values
   !     FOUT   - Fortran unit number of output file
   !     SELFG  - select data sets flag, if 1 user can select data sets
   !              and values are assumed to be simulated/observed
   !     LTITLE - titles for each of two data sets
   !     BADVAL - array containing value recognized as missing for
   !              each of the time series
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     TUNITS - time units
   !     TSTEP  - time step
   !     DTRAN  - transformation function
   !     ZANB   -
   !     ZB     -
   !     ZA     -
   !     ZBNA   -
   !     ZAB    -
   !     TNUM   -
   !     TSDIF  -
   !     TPDIF  -
   !     TSDIF2 -
   !     TPDIF2 -
   !     TBIAS  -
   !     TPBIAS -
   !     STEST  -
   !     ETOT   -
   !     CPCTA  -
   !     CPCTB  -

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS   + + +
   DATA errint/ -60.0, -30.0, -10.0, 0.0, 10.0, 30.0, 60.0/

   !     + + + END SPECIFICATIONS + + +

   Za = 0
   Zb = 0
   Zab = 0
   Zanb = 0
   Zbna = 0
   nbval = 0

   DO i = 1, Nci
      numa(i) = 0
      numb(i) = 0
      bias(i) = 0.0
      suma(i) = 0.0
      sumb(i) = 0.0
      sdif(i) = 0.0
      sdif2(i) = 0.0
      pdif(i) = 0.0
      pdif2(i) = 0.0
      pbias(i) = 0.0
      DO k = 1, 8
         ematrx(i, k) = 0
      END DO
   END DO

   !     begin loop to fill class intervals.
   zero = 1.0E-9
   DO np = 1, Npts
      !       A is simulated,   B is observed
      a = np
      b = np + Npts
      IF (abs(Yx(a) - Badval(1)) > zero .AND. abs(Yx(b) - Badval(2)) > zero) THEN
         !         both values are assumed valid
         i = Nci + 1
         Loop_2_1: DO
            i = i - 1
            IF (Yx(a) >= Class(i) .OR. i <= 1) THEN
               numa(i) = numa(i) + 1
               suma(i) = suma(i) + Yx(a)

               j = Nci + 1
               DO
                  j = j - 1
                  IF (Yx(b) >= Class(j) .OR. j <= 1) THEN
                     sumb(j) = sumb(j) + Yx(b)
                     numb(j) = numb(j) + 1

                     dif = Yx(a) - Yx(b)
                     sdif(j) = sdif(j) + abs(dif)
                     sdif2(j) = sdif2(j) + (dif)**2
                     IF (abs(Yx(b)) > zero) THEN
                        pdif(j) = pdif(j) + abs(dif) / Yx(b)
                        pdif2(j) = pdif2(j) + (dif / Yx(b))**2
                        pbias(j) = pbias(j) + dif / Yx(b)
                     END IF
                     bias(j) = bias(j) + dif

                     !         do zero event counter
                     IF (abs(Yx(a)) < zero) THEN
                        Za = Za + 1
                        IF (abs(Yx(b)) < zero) THEN
                           Zb = Zb + 1
                           Zab = Zab + 1
                        ELSE
                           Zanb = Zanb + 1
                        END IF
                     ELSE IF (abs(Yx(b)) < zero) THEN
                        Zb = Zb + 1
                        Zbna = Zbna + 1
                     END IF

                     !         compute error matrix
                     k = 0
                     x = Yx(b)
                     IF (x <= 0.0) x = Class(j)
                     IF (x <= 0.0) THEN
                        x = 0.0
                     ELSE
                        x = 100.0 * dif / x
                     END IF
                     DO
                        k = k + 1
                        IF (k >= 7 .OR. x <= errint(k)) THEN
                           ematrx(j, k) = ematrx(j, k) + 1
                           EXIT Loop_2_1
                        END IF
                     END DO
                  END IF
               END DO
            END IF
         END DO Loop_2_1
      ELSE
         !         bad/missing value on simulated or(and) observed
         nbval = nbval + 1
      END IF
   END DO

   !     print the flow duration tables
   CALL tscout(Ltitle, Nci, Class, Fout, Selfg, Zanb, Zb, Za, Zbna, Zab, numa, ematrx, numb, &
         & nbval, sdif, sdif2, bias, suma, sumb, pdif, pdif2, pbias, Tnum, Tsdif, Tpdif, &
         & Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, Cpcta, Cpctb)

END SUBROUTINE tscbwd


SUBROUTINE tscout(Ltitle, Nci, Class, Fout, Selfg, Zanb, Zb, Za, Zbna, Zab, Numa, Ematrx, Numb, &
      & Nbval, Sdif, Sdif2, Bias, Suma, Sumb, Pdif, Pdif2, Pbias, Tnum, Tsdif, Tpdif, &
      & Tsdif2, Tpdif2, Tbias, Tpbias, Stest, Etot, Cpcta, Cpctb)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nci
   CHARACTER(1), DIMENSION(80, 2) :: Ltitle
   REAL, INTENT(IN), DIMENSION(Nci) :: Class
   INTEGER, INTENT(IN) :: Fout
   INTEGER, INTENT(IN) :: Selfg
   INTEGER, INTENT(IN) :: Zanb
   INTEGER, INTENT(IN) :: Zb
   INTEGER, INTENT(IN) :: Za
   INTEGER, INTENT(IN) :: Zbna
   INTEGER, INTENT(IN) :: Zab
   INTEGER, INTENT(IN), DIMENSION(35) :: Numa
   INTEGER, INTENT(IN), DIMENSION(35, 8) :: Ematrx
   INTEGER, INTENT(IN), DIMENSION(35) :: Numb
   INTEGER, INTENT(IN) :: Nbval
   REAL, INTENT(IN), DIMENSION(35) :: Sdif
   REAL, INTENT(IN), DIMENSION(35) :: Sdif2
   REAL, INTENT(IN), DIMENSION(35) :: Bias
   REAL, INTENT(INOUT), DIMENSION(35) :: Suma
   REAL, INTENT(INOUT), DIMENSION(35) :: Sumb
   REAL, INTENT(IN), DIMENSION(35) :: Pdif
   REAL, INTENT(IN), DIMENSION(35) :: Pdif2
   REAL, INTENT(IN), DIMENSION(35) :: Pbias
   INTEGER, INTENT(INOUT) :: Tnum
   REAL, INTENT(INOUT) :: Tsdif
   REAL, INTENT(INOUT) :: Tpdif
   REAL, INTENT(INOUT) :: Tsdif2
   REAL, INTENT(INOUT) :: Tpdif2
   REAL, INTENT(INOUT) :: Tbias
   REAL, INTENT(INOUT) :: Tpbias
   REAL, INTENT(INOUT) :: Stest
   INTEGER, INTENT(INOUT), DIMENSION(8) :: Etot
   REAL, INTENT(INOUT), DIMENSION(35) :: Cpcta
   REAL, INTENT(INOUT), DIMENSION(35) :: Cpctb
   !
   ! Local variable declarations
   !
   REAL :: aberr, bi, paberr, pbi, pcuma, pcumb, psterr, sterr, tpcta, tpctb, tsuma, tsumb
   INTEGER :: cnuma, cnumb, i, i0, i8, i80, k
   INTEGER, DIMENSION(5) :: ival
   REAL, DIMENSION(35) :: pcta, pctb
   EXTERNAL ctrstr, zipi
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine prints the flow-duration table for use in comparing
   !     2 time series.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NCI    - number of class intervals
   !     CLASS  - array of class interval values
   !     FOUT   - Fortran unit number of output file
   !     SELFG  - select data sets flag, if 1 user can select data sets
   !              and values are assumed to be simulated/observed
   !     LTITLE - titles for each of two data sets
   !     ZANB   -
   !     ZB     -
   !     ZA     -
   !     ZBNA   -
   !     ZAB    -
   !     TNUM   -
   !     TSDIF  -
   !     TPDIF  -
   !     TSDIF2 -
   !     TPDIF2 -
   !     TBIAS  -
   !     TPBIAS -
   !     STEST  -
   !     ETOT   -
   !     CPCTA  -
   !     CPCTB  -

   !     + + + LOCAL VARIABLES   + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i8 = 8
   i80 = 80

   !     table includes error analysis
   Tbias = 0.0
   Tnum = 0
   Tsdif = 0.0
   Tsdif2 = 0.0
   tpcta = 0.0
   tpctb = 0.0
   tsuma = 0.0
   tsumb = 0.0
   Tpdif = 0.0
   Tpdif2 = 0.0
   Tpbias = 0.0

   DO i = 1, Nci
      Tnum = Tnum + Numb(i)
      tsuma = tsuma + Suma(i)
      tsumb = tsumb + Sumb(i)
      Tsdif = Tsdif + Sdif(i)
      Tsdif2 = Tsdif2 + Sdif2(i)
      Tbias = Tbias + Bias(i)
      Tpdif = Tpdif + Pdif(i)
      Tpdif2 = Tpdif2 + Pdif2(i)
      Tpbias = Tpbias + Pbias(i)
   END DO

   !     write out heading
   CALL ctrstr(i80, Ltitle(1, 1))
   CALL ctrstr(i80, Ltitle(1, 2))
   WRITE(Fout, 99001)
   WRITE(Fout, 99002)(Ltitle(i, 1), i = 1, 80)
   WRITE(Fout, 99002)(Ltitle(i, 2), i = 1, 80)
   WRITE(Fout, 99010)
   WRITE(Fout, 99013)
   !2004 FORMAT (1X,F9.2,I10,F10.2,I10,F10.2)
   !2005 FORMAT (I8)
   !2007 FORMAT (/I7,' values were tagged missing and excluded from',
   !    &            ' analysis.')
   !2020 FORMAT (1X,F8.1,5(2X,F9.1))
   !2021 FORMAT (1X,F8.1,2X,F9.0,2(2X,F9.1,2X,F9.0))
   99013 FORMAT("                           Mean               Root", &
         &" mean"/"   Lower    Number    absolute error(1)     square", &
         &" error(2)        Bias(3)      "/ &
         &"   class      of     ------------------- ---------", &
         &"---------- -------------------"/ &
         &"   limit     cases   Average    Percent   Average ", &
         &"   Percent  Average   Percent "/ &
         &" --------- --------- --------- --------- ---------", &
         &" --------- --------- ---------")

   pcta(1) = 0.0
   pctb(1) = 0.0
   DO i = 1, Nci
      pcta(i) = 100.0 * real(Numa(i)) / real(Tnum)
      pctb(i) = 100.0 * real(Numb(i)) / real(Tnum)
      tpcta = tpcta + pcta(i)
      tpctb = tpctb + pctb(i)
      IF (Numb(i) >= 1) THEN
         aberr = Sdif(i) / real(Numb(i))
         sterr = sqrt(Sdif2(i) / real(Numb(i)))
         bi = Bias(i) / real(Numb(i))
         paberr = 100.0 * Pdif(i) / real(Numb(i))
         psterr = 100.0 * sqrt(Pdif2(i) / real(Numb(i)))
         pbi = 100.0 * Pbias(i) / real(Numb(i))
      ELSE
         aberr = 0.0
         sterr = 0.0
         bi = 0.0
         paberr = 0.0
         psterr = 0.0
         pbi = 0.0
      END IF

      IF (i == 1 .AND. Zb > 0) THEN
         WRITE(Fout, 99004) Class(i), Numb(i), aberr, sterr, bi
         99004 FORMAT(1X, f9.2, i9, 1X, 3(f10.3, 8X, "* "))
      ELSE
         WRITE(Fout, 99003) Class(i), Numb(i), aberr, paberr, sterr, psterr, bi, pbi
         99003 FORMAT(1X, f9.2, i9, 1X, 3(f10.3, f10.1))
      END IF
   END DO

   WRITE(Fout, 99014)
   99014 FORMAT(" --------- --------- --------- --------- ---------", &
         &" --------- --------- ---------")
   Tsdif = Tsdif / real(Tnum)
   Tsdif2 = sqrt(Tsdif2 / real(Tnum))
   !kmf  corrected missplaced sqrt in tpdif and tpdif2, Mar 23, 98
   !kmf  TPDIF = 100.0*SQRT(TPDIF/REAL(TNUM))
   !kmf  TPDIF2 = 100.0*TPDIF2/REAL(TNUM)
   Tpdif = 100.0 * Tpdif / real(Tnum)
   Tpdif2 = 100.0 * sqrt(Tpdif2 / real(Tnum))
   Tpbias = 100.0 * Tpbias / real(Tnum)
   Tbias = Tbias / real(Tnum)
   IF (Zb < 1) THEN
      WRITE(Fout, 99005) Tnum, Tsdif, Tpdif, Tsdif2, Tpdif2, Tbias, Tpbias
      !2004 FORMAT (1X,F9.2,I10,F10.2,I10,F10.2)
      99005 FORMAT(10X, i9, 1X, 3(f10.3, f10.1))
   ELSE
      WRITE(Fout, 99006) Tnum, Tsdif, Tsdif2, Tbias
      99006 FORMAT(10X, i9, 1X, 3(f10.3, 8X, "* "))
   END IF

   IF (Nbval > 0) THEN
      !       print out number of bad/missing values
      WRITE(Fout, 99016) Nbval
      99016 FORMAT(/" Number of pairs with a bad (missing) value not ", "used in analysis =", i8)
      WRITE(Fout, 99010)
   END IF

   !     standard error of estimate
   Stest = sqrt((real(Tnum) / real(Tnum - 1)) * (Tsdif2**2 - Tbias**2))
   IF (Selfg == 1) THEN
      !       use sim/obs wording
      WRITE(Fout, 99015) Stest
      99015 FORMAT(/" Standard error of estimate = ", f10.2/10X, &
            &"= square root((n/n-1)*((tot.col.5)**2-(tot.col.7)**2))"// &
            &" (1) Average = sum(|S-O|/n)"/ &
            "     Percent = 100 * (sum(|S-O|/O))/n  for all O > 0" &
            & /" (2) Average = square root(sum((S-O)**2)/n)"/ &
            &"     Percent = 100 * square root(sum(((S-O)/O)**2)/n) for all", &
            &" O > 0"/" (3) Average = sum (S-O)/n"/ &
            &"     Percent = 100 * sum (((S-O)/O)/n)  for all O > 0"/)
   ELSE
      !       use data set number wording
      WRITE(Fout, 99017) Stest
      99017 FORMAT(/" Standard error of estimate = ", f10.2/10X, &
            &"= square root((n/n-1)*((tot.col.5)**2-(tot.col.7)**2))"// &
            &" (1) Average = sum(|DS1-DS2|/n)"/ &
            &"     Percent = 100 * (sum(|DS1-DS2|/DS2))/n  for all DS2 > 0"/ &
            &" (2) Average = square root(sum((DS1-DS2)**2)/n)"/ &
            &"     Percent = 100 * square root(sum(((DS1-DS2)/DS2)**2)/n)", &
            &" for all DS2 > 0"/" (3) Average = sum (DS1-DS2)/n"/ &
            &"     Percent = 100 * sum (((DS1-DS2)/DS2)/n)  for all DS2 > 0"/)
   END IF
   WRITE(Fout, 99010)

   !     write 2nd table
   !     write heading
   WRITE(Fout, 99001)
   WRITE(Fout, 99002)(Ltitle(i, 1), i = 1, 80)
   WRITE(Fout, 99002)(Ltitle(i, 2), i = 1, 80)
   WRITE(Fout, 99010)
   !     WRITE (FOUT,2072) (LBV(I,1),I=1,20), (LBV(I,2),I=1,20)
   IF (Selfg == 1) THEN
      !       use sim/obs wording
      WRITE(Fout, 99018)
      99018 FORMAT("         Cases equal or exceeding lower"/ &
            &"          limit & less then upper limit     Percen", &
            &"t cases"/"           ----------------------------       equa", &
            &"l or        Average of cases"/ &
            "   Lower     Cases         Percent         exceedi", &
            &"ng limit   within class limits"/ &
            &"   class   --------- ------------------- ---------", &
            &"---------- -------------------"/ &
            &"   limit   Sim   Obs Simulated  Observed Simulated", &
            &"  Observed Simulated  Observed"/ &
            &" --------- ---- ---- --------- --------- ---------", &
            &" --------- --------- ---------"/)
   ELSE
      !       use data set number wording
      WRITE(Fout, 99019)
      99019 FORMAT("         Cases equal or exceeding lower"/ &
            &"          limit & less then upper limit     Percen", &
            &"t cases"/"           ----------------------------       equa", &
            &"l or        Average of cases"/ &
            "   Lower     Cases         Percent         exceedi", &
            &"ng limit   within class limits"/ &
            &"   class   --------- ------------------- ---------", &
            &"---------- -------------------"/ &
            &"   limit   Dsn1 Dsn2  DataSet1  DataSet2  DataSet1", &
            &"  DataSet2  DataSet1  DataSet2"/ &
            &" --------- ---- ---- --------- --------- ---------", &
            &" --------- --------- ---------"/)
   END IF
   !     write contents of table
   cnuma = Tnum
   cnumb = Tnum
   Cpcta(1) = 100.0
   Cpctb(1) = 100.0
   DO i = 1, Nci
      IF (Numa(i) > 0) Suma(i) = Suma(i) / real(Numa(i))
      IF (Numb(i) > 0) Sumb(i) = Sumb(i) / real(Numb(i))
      IF (i > 1) cnuma = cnuma - Numa(i - 1)
      IF (i > 1) cnumb = cnumb - Numb(i - 1)
      pcuma = 100.0 * real(cnuma) / real(Tnum)
      pcumb = 100.0 * real(cnumb) / real(Tnum)
      Cpcta(i) = pcuma
      Cpctb(i) = pcumb
      WRITE(Fout, 99007) Class(i), Numa(i), Numb(i), pcta(i), pctb(i), Cpcta(i), Cpctb(i), &
            & Suma(i), Sumb(i)
      99007 FORMAT(1X, f9.2, i5, i5, 4F10.2, 2F10.2)
   END DO
   WRITE(Fout, 99020)
   99020 FORMAT(" --------- ---- ---- --------- --------- ----------", &
         &" --------- --------- ---------")
   tsuma = tsuma / real(Tnum)
   tsumb = tsumb / real(Tnum)
   WRITE(Fout, 99008) Tnum, Tnum, tpcta, tpctb, tsuma, tsumb
   99008 FORMAT(9X, i6, i6, f9.2, f10.2, 20X, 2F10.2//)

   IF ((Za + Zb + Zab + Zanb + Zbna) > 0) THEN
      WRITE(Fout, 99009)
      99009 FORMAT(1X, i5, 1X, 73A1)
      !       _____ MEASURED ARE ZERO
      !       _____ SIMULATED ARE ZERO
      !       _____ MEASURED ARE ZERO WHEN SIMULATED ARE ZERO
      !       _____ MEASURED ARE ZERO WHEN SIMULATED ARE NOT ZERO
      !       _____ MEASURED ARE NOT ZERO WHEN SIMULATED ARE ZERO
      ival(1) = Zb
      ival(2) = Za
      ival(3) = Zab
      ival(4) = Zbna
      ival(5) = Zanb
      IF (Selfg == 1) THEN
         !         use sim/observed wording
         WRITE(Fout, 99021)(ival(i), i = 1, 5)
         99021 FORMAT(/1X, i8, " Observed values are zero"/1X, i8, " Simulated values are zero"/1X,&
               i8, &
               &" Observed values are zero when simulated are zero"/1X, i8, &
               &" Observed values are zero when simulated are not"/1X, i8, &
               &" Observed values are not zero when simulated are"/)
      ELSE
         !         use data set number wording
         WRITE(Fout, 99022)(ival(i), i = 1, 5)
         99022 FORMAT(/1X, i8, " DataSet2 values are zero"/1X, i8, " DataSet1 values are zero"/1X, &
               i8, &
               &" DataSet2 values are zero when DataSet1 values are zero"/1X, i8, &
               &" DataSet2 values are zero when DataSet1 values are not"/1X, i8, &
               &" DataSet2 values are not zero when DataSet1 values are"/)
      END IF
   END IF

   !     write bias table
   !     write heading
   WRITE(Fout, 99001)
   WRITE(Fout, 99002)(Ltitle(i, 1), i = 1, 80)
   WRITE(Fout, 99002)(Ltitle(i, 2), i = 1, 80)
   WRITE(Fout, 99023)
   99023 FORMAT(/"   Lower         Number of occurrences between indicated", &
         &" deviations    "/"   class    --------------------------------------------", &
         &"-----------------"/"   limit          -60%    -30%    -10%      0%     10% ", &
         &"    30%     60%"/" ---------  --------------------------------------------", &
         &"-----------------")
   !     write contents of table
   CALL zipi(i8, i0, Etot)
   DO i = 1, Nci
      WRITE(Fout, 99011) Class(i), (Ematrx(i, k), k = 1, 8)
      99011 FORMAT(1X, f9.2, i7, 7I8)
      DO k = 1, 8
         Etot(k) = Etot(k) + Ematrx(i, k)
      END DO
   END DO
   WRITE(Fout, 99012)(Etot(k), k = 1, 8)
   99012 FORMAT(" ---------  --------------------------------------------", "-----------------"/9X,&
         & 8I8//)

   !     + + + OUTPUT FORMATS   + + +
   99001 FORMAT("1")
   99002 FORMAT(80A1)
   99010 FORMAT(" ")

END SUBROUTINE tscout
