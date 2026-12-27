SUBROUTINE zintbk(Data, Nsd, Ned, Juls, Istime, Intd, Ndinws, Wrkspc, Ndata, Julswk, Intlw, &
      Ofsetw, Istat, Iflag)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(OUT), DIMENSION(*) :: Data
   INTEGER, INTENT(IN) :: Nsd
   INTEGER, INTENT(IN) :: Ned
   INTEGER(KIND=INT32), INTENT(IN) :: Juls
   INTEGER, INTENT(IN) :: Istime
   INTEGER(KIND=INT32), INTENT(IN) :: Intd
   INTEGER, INTENT(IN) :: Ndinws
   REAL, INTENT(IN), DIMENSION(*) :: Wrkspc
   INTEGER, INTENT(INOUT) :: Ndata
   INTEGER(KIND=INT32), INTENT(IN) :: Julswk
   INTEGER(KIND=INT32), INTENT(IN) :: Intlw
   REAL, INTENT(OUT) :: Ofsetw
   INTEGER, INTENT(OUT) :: Istat
   INTEGER, INTENT(INOUT) :: Iflag
   !
   ! Local variable declarations
   !
   INTEGER :: i, idayof, idummy, ieday, iemon, ieyr, it, k, kint, lim, m, mn, n, nday, nnn, nswks, &
         nx
   INTEGER(KIND=INT32) :: ibeg, iend, iofs, j
   INTEGER, EXTERNAL :: idaywk, inctim, jliymd, nopers
   REAL :: ofsetd, r, r1, r11, r2, r21, rfrac, rint, rm, temp
   EXTERNAL zofset
   !
   ! End of declarations
   !

   !     Interpolate block for ZTSINT

   !     Given info in array  WRKSPC  with the date for period 1 of
   !     JULSWK.  WRKSPC will contain some data before and after
   !     the time window for interpolation needs.

   !     Put interpolated data from array WRKSPC into DATA array, up to
   !     maximum of NDINWS with date/time for location 1 of JULS/ISTIME
   !     and date/time for the last location of JULE/IETIME.

   !     The interval for array WRKSPC is INTLW and for array DATA is INTD.

   !     If IFLAG = 1, data is PERIOD - AVERAGE
   !     If IFLAG = 2, data is PERIOD - CUMULATIVE
   !     If IFLAG = 3, data is INSTANEOUS VALUE
   !     If IFLAG = 4, data is INSTANEOUS CUMULATIVE

   !ADD C.ZDSSMZ

   Istat = 0
   IF (MLevel >= 9) WRITE(MUnit, 99001) Nsd, Ned, Juls, Istime, Ndinws, Julswk
   99001 FORMAT(t20, "----- ENTERING ZINTBK ", /, t10, "NSD = ", i5, t25, "NED = ", i5, /, t10, &
         "JULS = ", i5, t25, "ISTIME = ", i5, /, t10, "NDINWS = ", i5, t25, "JULSWK = ", i5)

   !     Get the number of periods from start of WRKSPC to data.
   !     Update the time to prevent truncation.
   j = Juls
   i = Istime
   CALL zofset(j, i, Intd, 1, iofs)

   nswks = nopers(Intd, 0, Julswk, 0, j, i)
   !     If an offset existed, ZOFSET upped time to nearest interval.
   !     Therefore NSWKS needs to be decremented ot adhust for this.
   IF (iofs > 0) nswks = nswks - 1
   ofsetd = float(iofs) / float(Intd)
   IF (MLevel >= 9) WRITE(MUnit, 99002) ofsetd, Ofsetw
   99002 FORMAT(" CALCULATED OFFSETS, OFSETD, OFSETW = ", 2F12.6)

   IF (MLevel >= 9) WRITE(MUnit, '('' NSWKS = '',I5)') nswks
   !     Cechk for a starting date earlier than what we have.
   IF (nswks < -35) THEN

      !     ------ERROR CONDITIONS-------

      WRITE(MUnit, 99003) Juls, Istime, nswks, Julswk
      99003 FORMAT(//, " *****  ERROR - ZINTBK - STARTING DATE BAD", 4(2X, i6)/)
      Istat = 21
      RETURN
   ELSE

      !     Find upper limit.

      n = Ndinws - nswks + 1
      nx = Ned
      IF (nx < n) n = nx
      lim = n

      m = nswks
      kint = Intd / Intlw
      idayof = 0
      IF ((Intd == 10080) .AND. (Intlw == 1440)) THEN
         nday = idaywk(Julswk)
         idayof = 8 - nday
      END IF

      IF (MLevel >= 9) WRITE(MUnit, 99004) nswks, Ndinws, n, lim, kint
      99004 FORMAT(t20, " --- ZINTBK CALCULATIONS --", /, t10, "NSWKS = ", i5, t25, "NDINWS = ", i5&
            , /, &
            t10, "N = ", i5, t25, "LIM = ", i5, /, t10, "KINT = ", i5)

      !     Determine if we need to interpolate the data.
      IF ((Intd == 43200) .AND. (Intlw == 1440)) THEN

         !     Move monthly data

         idummy = jliymd(Juls, ieyr, iemon, ieday)

         IF (Iflag <= 2) THEN
            DO i = Nsd, lim
               nnn = 1440
               mn = m - 1
               k = inctim(Intd, 0, mn, Julswk, 0, ibeg, it)
               k = inctim(Intd, 0, 1, ibeg, nnn, iend, it)
               IF (ieday >= 27) THEN
                  ibeg = ibeg - Julswk + 2
                  iend = iend - Julswk
               ELSE
                  ibeg = ibeg - Julswk + ieday + 2
                  iend = iend - Julswk + ieday
               END IF
               m = m + 1

               temp = 0.0
               DO n = ibeg, iend
                  !     Check for missing data.
                  IF ((Wrkspc(n + 35) <= -901.0) .AND. (Wrkspc(n + 35) >= -903.0)) GOTO 5
                  !     Sum data.
                  temp = temp + Wrkspc(n + 35)
               END DO

               !     Divide by relative time length.
               IF (Iflag == 1) THEN
                  it = iend - ibeg + 1
                  Data(i) = temp / float(it)
               ELSE
                  Data(i) = temp
               END IF
               CYCLE

               !     Missing data flag.
               5 Data(i) = Wrkspc(n + 35)

            END DO

         ELSE

            !     - - Instantaneous data
            DO i = Nsd, lim
               nnn = 1440
               mn = m - 1
               k = inctim(Intd, 0, mn, Julswk, 0, ibeg, it)
               k = inctim(Intd, 0, 1, ibeg, nnn, iend, it)
               IF (ieday >= 27) THEN
                  ibeg = ibeg - Julswk + 2
                  iend = iend - Julswk
               ELSE
                  ibeg = ibeg - Julswk + ieday + 2
                  iend = iend - Julswk + ieday
               END IF
               IF ((ofsetd == 0) .AND. (Ofsetw == 0)) THEN
                  Data(i) = Wrkspc(iend + 35)
               ELSE
                  rint = float(Intd) / float(Intlw)
                  IF (Ofsetw <= 0.0001) Ofsetw = 1.0
                  rm = float(m) + ofsetd
                  r = rm * rint + (1.0 - Ofsetw) + 0.0001
                  rfrac = amod(r, 1.0)

                  !     Check for missing data values
                  IF ((rfrac > 0.001) .AND. (Wrkspc(iend + 36) < -900.0) .AND. (Wrkspc(iend + 36) >&
                        -903.0)) &
                        THEN

                     !     Missing data flag
                     Data(i) = Wrkspc(iend + 36)
                  ELSE IF ((rfrac < 0.99) .AND. (Wrkspc(iend + 35) < -900.0) .AND. &
                           (Wrkspc(iend + 35) > -903.0)) THEN
                     Data(i) = Wrkspc(iend + 35)
                  ELSE

                     !     Interpolate data values.
                     Data(i) = (Wrkspc(iend + 36) * rfrac) + (Wrkspc(iend + 35) * (1.0 - rfrac))
                  END IF

               END IF
               m = m + 1
            END DO
         END IF
      ELSE
         IF (mod(Intd, Intlw) == 0) THEN
            IF (Intlw > Intd) GOTO 20

            !     Check for equal interval data with the same offset.
            IF ((ofsetd == Ofsetw) .AND. (kint == 1)) THEN
               IF (ofsetd == 0) THEN
                  m = nswks - 1
               ELSE
                  m = nswks
               END IF
               GOTO 10
            END IF

            IF ((ofsetd/=0.0) .OR. (Ofsetw/=0.0)) GOTO 20

            !     Now actually move block.
            !     Simple move - No interpolation required (may require average).
            m = nswks - 1
            !     If instantaneous data or equal intervals, just make simple move.
            IF ((Iflag < 3) .AND. (kint/=1)) THEN

               !     Move PERIOD AVERAGE or CUM.
               !     Locate array location, and location one data interval earlier.
               !     Add all data in this rnage, then divide this by the relative
               !     time length.
               DO i = Nsd, lim
                  k = (m * kint) + 1 + idayof
                  m = m + 1
                  j = m * kint + idayof

                  temp = 0.0
                  DO n = k, j
                     IF (MLevel >= 9) WRITE(MUnit, 99005) n, Wrkspc(n + 35), temp
                     99005 FORMAT(" ZINTBK,II,N,WRK,TEMP=", i8, 2F12.1)
                     !     Check for missing data.
                     IF ((Wrkspc(n + 35) <= -901.0) .AND. (Wrkspc(n + 35) >= -902.0)) GOTO 6
                     !     Sum data.
                     temp = temp + Wrkspc(n + 35)
                  END DO

                  !     Divide by relative time length.
                  IF (Iflag == 1) THEN
                     Data(i) = temp / float(kint)
                  ELSE IF (Iflag == 2) THEN
                     Data(i) = temp
                  ELSE
                     Data(i) = -903.0
                  END IF

                  IF (MLevel >= 9) WRITE(MUnit, 99006) kint, i, m, k, j, temp, Data(i)
                  99006 FORMAT(" MOVBK, KINT,I,M,K,J,TEMP,DATA = ", 5I5, 2F12.1)
                  CYCLE

                  !     Missing data flag.
                  6 Data(i) = Wrkspc(n + 35)

               END DO
               GOTO 100
            END IF

            !     Move instantaneous or equal interval data.
            10 DO i = Nsd, lim
               m = m + 1
               j = m * kint
               Data(i) = Wrkspc(j + 35)
            END DO
            GOTO 100
         END IF

         !     Non divisable intervals - interpolation required.
         !     Get real ratio of intervals.
         20 rint = float(Intd) / float(Intlw)
         IF (Ofsetw <= 0.0001) Ofsetw = 1.0

         !     Check if instantaneous or period.
         IF (Iflag <= 2) THEN

            !     PERIOD AVERAG or  CUM data.
            !     Find real location of data point in array, then get closest
            !     following integer location.  Subtract one interval from real
            !     location, and get closest prior integer location.
            !     Sum all data between these points, subtract end values not
            !     in our range, then divide by the realtive time length.
            loop430: DO i = Nsd, lim
               rm = float(m - 1) + ofsetd
               r1 = rm * rint + (1.0 - Ofsetw) + 0.0001
               r2 = r1 + rint

               !     R1 and R2 will be truncated - make sure truncation is in a
               !     positive direction (IE., 134.653 goes to 135, and -1.32 goes
               !     to -1).  This is done by adding 41   as a real and
               !     then subtracting 40 as an integer.
               r11 = r1 + 41.0
               r21 = r2 + 41.0
               k = ifix(r11) - 40
               j = ifix(r21) - 40
               m = m + 1

               !     Make sure we are not getting data beyond what we have.
               IF (j > Ndata) EXIT loop430

               Data(i) = 0.0
               DO n = k, j
                  !     Check for missing values.
                  IF ((Wrkspc(n + 35) < -900.0) .AND. (Wrkspc(n + 35) > -903.0)) THEN
                     IF ((n == j) .AND. ((k < j) .AND. (Intd < Intlw))) THEN
                        IF (Iflag == 2) Data(i) = Data(i) * rint
                        IF (Iflag == 1) Data(i) = Data(i)
                        CYCLE loop430
                     END IF
                     GOTO 25
                  END IF
                  !     Add data.
                  Data(i) = Data(i) + Wrkspc(n + 35)
               END DO

               !     Subtract off data portions out of range.
               Data(i) = Data(i) - (r1 - float(k - 1)) * Wrkspc(k + 35) &
                     - (float(j) - r2) * Wrkspc(j + 35)
               !     Divide by the relative time length.
               IF (Iflag == 1) Data(i) = Data(i) / rint

               CYCLE loop430

               !     Missing data found.
               25 Data(i) = Wrkspc(n + 35)

            END DO loop430
         ELSE

            !     Instantaneous data.
            !     Get the real array location.  Then find the integer location
            !     prior to and after this point.
            !     Interpolate between these two data values.
            Loop_1_1: DO i = Nsd, lim
               rm = float(m) + ofsetd
               r = rm * rint + (1.0 - Ofsetw) + 0.0001
               !     R1 will be truncated - make sure truncation is in a
               !     negative direction (IE., 134.653 goes to 134, and -1.32 goes
               !     to -2).  This is done by adding 40 as a real
               !     and then subtracting 40 as an integer.
               r1 = r + 40.0
               j = ifix(r1) - 40
               k = j + 1
               m = m + 1
               IF (k > Ndata) EXIT Loop_1_1
               rfrac = amod(r, 1.0)

               !     Check for missing data values.
               IF ((rfrac > 0.001) .AND. (Wrkspc(k + 35) < -900.0) .AND. (Wrkspc(k + 35) > -903.0))&
                     THEN

                  !     Missing data values.
                  Data(i) = Wrkspc(k + 35)
               ELSE IF ((rfrac < 0.99) .AND. (Wrkspc(j + 35) < -900.0) .AND. (Wrkspc(j + 35) > &
                        -903.0) &
                        ) THEN
                  Data(i) = Wrkspc(j + 35)
               ELSE

                  !     Interpolate data values.
                  Data(i) = (Wrkspc(k + 35) * rfrac) + (Wrkspc(j + 35) * (1.0 - rfrac))
               END IF

            END DO Loop_1_1
         END IF
      END IF
   END IF
   100 RETURN

END SUBROUTINE zintbk
