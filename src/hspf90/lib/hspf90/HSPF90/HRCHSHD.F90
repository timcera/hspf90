SUBROUTINE pshade(Rval)
   USE hspf_crintp_storage, ONLY: &
         ecount => crinv2_ecount
   USE hspf_scratch_crhsh, ONLY: &
         denl, &
         denr, &
         disl, &
         disr, &
         dlt1, &
         habsl, &
         habsr, &
         hdeml, &
         hdemr, &
         latdeg, &
         latrad, &
         londeg, &
         lonstd, &
         messu, &
         msgfl, &
         mxpl, &
         mxsp, &
         nssp, &
         nvpl, &
         nvpr, &
         rchno, &
         skop, &
         so, &
         topfl, &
         tsa, &
         tsal, &
         tsar, &
         vegfl, &
         vsal, &
         vsar, &
         widl, &
         widr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process shade input data.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(7) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RVAL   - parameters from table SHADE-PARM

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH1 + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp, toperr, vegerr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, rtopog, rveg

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     cluster containing error and warning message details
   sclu = 344

   TOpfl = INT(Rval(2), KIND=KIND(TOpfl))
   VEgfl = INT(Rval(3), KIND=KIND(VEgfl))
   NSsp = INT(Rval(4), KIND=KIND(NSsp))
   LAtdeg = Rval(5)
   LOndeg = Rval(6)
   LOnstd = Rval(7)
   LAtrad = LAtdeg * 0.0174533
   IF (LOnstd > 0) DLt1 = -(LOnstd - LOndeg) / 15.0
   IF (LOnstd < 0) DLt1 = (LOnstd - LOndeg) / 15.0

   !     get topographic shade data
   CALL rtopog(TOpfl, NSsp, MXSP, RChno, SO, TSa, TSal, TSar, toperr)

   IF (toperr == 1) THEN
      !       error reading topographic data file
      sgrp = 11
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

   !     get vegetation data
   CALL rveg(VEgfl, NSsp, MXSP, MXPL, RChno, TSal, TSar, SKop, VSal, VSar, NVpl, NVpr, DIsl, DIsr, &
         & WIdl, WIdr, HAbsl, HAbsr, HDeml, HDemr, DEnl, DEnr, vegerr)

   IF (vegerr == 1) THEN
      !       error reading vegetation data file
      sgrp = 12
      CALL omsg(MEssu, MSgfl, sclu, sgrp, ECount)
   END IF

END SUBROUTINE pshade


SUBROUTINE rtopog(Topfl, Nssp, Mxsp, Rchno, So, Tsa, Tsal, Tsar, Errfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read topographic input file for reach and compute stream orientation
   !     and topographic shade angle in the two directions perpendicular to
   !     the stream.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Topfl
   INTEGER, INTENT(IN) :: Nssp
   INTEGER, INTENT(IN) :: Mxsp
   INTEGER, INTENT(IN) :: Rchno
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: So
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, 12) :: Tsa
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: Tsal
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: Tsar
   INTEGER, INTENT(OUT) :: Errfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TOPFL  - unit number of topographic data file
   !     NSSP   - number of stream sample points (SSP) in RCHRES
   !     MXSP   - maximum number of SSP's
   !     RCHNO  - RCHRES ID number for comparison with value from file
   !     SO     - stream orientation in units of radians
   !     TSA    - topographic shade angles in 12 directions (degrees, integer)
   !     TSAL   - topographic shade angle perpendicular to left bank (radians)
   !     TSAR   - topographic shade angle perpendicular to right bank (radians)
   !     ERRFG  - error flag (-) =0 if no errors; =1 if error(s) detected

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: az1, az2, azl, azldeg, azr, azrdeg, pi, xabs, yabs
   INTEGER :: i, irr, isp, j, j1, j2, nazl, nazr, nsp
   INTEGER, DIMENSION(250) :: xutm, yutm

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pi = 3.141592654
   Errfg = 0

   !     read topography data
   nsp = 0
   DO i = 1, Mxsp
      READ(Topfl, 99001, ERR=200, END=100) irr, isp, xutm(i), yutm(i), (Tsa(i, j), j = 1, 12)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2I4, 2I8, 17X, 12I3)
      IF (irr/=Rchno .OR. isp/=i) GOTO 200
      nsp = nsp + 1
   END DO

   !     number of sample points in the current RCHRES (RCHNO)
   100 IF (nsp == Nssp) THEN

      !     compute stream orientation and topographic shade angles in
      !     the two directions perpendicular to the stream
      DO i = 1, nsp
         IF (xutm(i + 1) > xutm(i) .AND. yutm(i + 1) == yutm(i)) THEN
            So(i) = 0.5 * pi
            Tsal(i) = Tsa(i, 1) * pi / 180.0
            Tsar(i) = Tsa(i, 7) * pi / 180.0
            GOTO 140
         END IF

         IF (xutm(i + 1) < xutm(i) .AND. yutm(i + 1) == yutm(i)) THEN
            So(i) = 1.5 * pi
            Tsal(i) = Tsa(i, 7) * pi / 180.0
            Tsar(i) = Tsa(i, 1) * pi / 180.0
            GOTO 140
         END IF
         !
         IF (xutm(i + 1) == xutm(i) .AND. yutm(i + 1) > yutm(i)) THEN
            So(i) = 0
            Tsal(i) = Tsa(i, 10) * pi / 180.0
            Tsar(i) = Tsa(i, 4) * pi / 180.0
            GOTO 140
         END IF

         IF (xutm(i + 1) == xutm(i) .AND. yutm(i + 1) < yutm(i)) THEN
            So(i) = pi
            Tsal(i) = Tsa(i, 4) * pi / 180.0
            Tsar(i) = Tsa(i, 10) * pi / 180.0
            GOTO 140
         END IF

         xabs = abs(xutm(i + 1) - xutm(i))
         yabs = abs(yutm(i + 1) - yutm(i))
         So(i) = atan(xabs / yabs)

         IF (xutm(i + 1) > xutm(i) .AND. yutm(i + 1) > yutm(i)) THEN
            So(i) = So(i)
            azl = So(i) + 1.5 * pi
            azr = So(i) + 0.5 * pi
            GOTO 120
         END IF
         !
         IF (xutm(i + 1) >= xutm(i) .AND. yutm(i + 1) < yutm(i)) THEN
            So(i) = pi - So(i)
            azl = So(i) - 0.5 * pi
            azr = So(i) + 0.5 * pi
            GOTO 120
         END IF
         !
         IF (xutm(i + 1) < xutm(i) .AND. yutm(i + 1) < yutm(i)) THEN
            So(i) = pi + So(i)
            azl = So(i) - 0.5 * pi
            azr = So(i) + 0.5 * pi
            GOTO 120
         END IF

         IF (xutm(i + 1) <= xutm(i) .AND. yutm(i + 1) > yutm(i)) THEN
            So(i) = 2.0 * pi - So(i)
            azl = So(i) - 0.5 * pi
            azr = So(i) - 1.5 * pi
         END IF

         120 azldeg = azl * 180.0 / pi
         azrdeg = azr * 180.0 / pi
         nazl = int(azldeg / 30.0)
         nazr = int(azrdeg / 30.0)

         az1 = azldeg - nazl * 30.0
         az2 = 30.0 - az1
         j1 = nazl + 1
         j2 = nazl + 2
         IF (j2 == 13) j2 = 1
         Tsal(i) = (az1 * Tsa(i, j1) + az2 * Tsa(i, j2)) / (30.0 * 180.0 / pi)

         az1 = azrdeg - nazr * 30.0
         az2 = 30.0 - az1
         j1 = nazr + 1
         j2 = nazr + 2
         IF (j2 == 13) j2 = 1
         Tsar(i) = (az1 * Tsa(i, j1) + az2 * Tsa(i, j2)) / (30.0 * 180.0 / pi)

         140 IF (i == (nsp - 1)) THEN
            Tsal(i + 1) = (az1 * Tsa(i + 1, j1) + az2 * Tsa(i + 1, j2)) / (30.0 * 180.0 / pi)
            Tsar(i + 1) = (az1 * Tsa(i + 1, j1) + az2 * Tsa(i + 1, j2)) / (30.0 * 180.0 / pi)
         END IF
      END DO

      !     orientation of the last two sample points assumed identical
      So(nsp) = So(nsp - 1)

      RETURN
   END IF

   !     error on read - one of the following occurred:
   !       error reading a number
   !       end of file before number of sample points (NSSP)
   !       incorrect sample point ID number (must be in numerical order)
   !       incorrect RCHRES ID number
   200 Errfg = 1

   !     completed processing

END SUBROUTINE rtopog


SUBROUTINE rveg(Vegfl, Nssp, Mxsp, Mxpl, Rchno, Tsal, Tsar, Skop, Vsal, Vsar, Nvpl, Nvpr, Disl, &
      & Disr, Widl, Widr, Habsl, Habsr, Hdeml, Hdemr, Denl, Denr, Errfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read vegetation input file for reach, identify highest forest
   !     polygon, and compute the vegetation shade angles and sky
   !     openness.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Vegfl
   INTEGER, INTENT(IN) :: Nssp
   INTEGER, INTENT(IN) :: Mxsp
   INTEGER, INTENT(IN) :: Mxpl
   INTEGER, INTENT(IN) :: Rchno
   REAL, INTENT(IN), DIMENSION(Mxsp) :: Tsal
   REAL, INTENT(IN), DIMENSION(Mxsp) :: Tsar
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: Skop
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: Vsal
   REAL, INTENT(OUT), DIMENSION(Mxsp) :: Vsar
   INTEGER, INTENT(OUT), DIMENSION(Mxsp) :: Nvpl
   INTEGER, INTENT(OUT), DIMENSION(Mxsp) :: Nvpr
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Disl
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Disr
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Widl
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Widr
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Habsl
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Habsr
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Hdeml
   INTEGER, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Hdemr
   REAL, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Denl
   REAL, INTENT(OUT), DIMENSION(Mxsp, Mxpl) :: Denr
   INTEGER, INTENT(OUT) :: Errfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     VEGFL  - unit number of vegetation data file
   !     NSSP   - number of stream sample points (SSP) in RCHRES
   !     MXSP   - maximum number of SSP's
   !     MXPL   - maximum number of polygons per SSP on each side of stream
   !     RCHNO  - RCHRES ID number for comparison with value from file
   !     SKOP   - sky openness (-) (0 - 1)
   !     TSAL   - topographic shade angle perpendicular to left bank (radians)
   !     TSAR   - topographic shade angle perpendicular to right bank (radians)
   !     VSAL   - vegetation shade angle perpendicular to left bank (radians)
   !     VSAR   - vegetation shade angle perpendicular to right bank (radians)
   !     NVPL   - number of vegetation polygons on left bank (-)
   !     NVPR   - number of vegetation polygons on right bank (-)
   !     DISL   - distance from left edge of stream to vegetation polygon (meters, integer)
   !     DISR   - distance from right edge of stream to vegetation polygon (meters, integer)
   !     WIDL   - width of vegetation polygon on left side of stream (meters, integer)
   !     WIDR   - width of vegetation polygon on right side of stream (meters, integer)
   !     HABSL  - average absolute height of left side vegetation polygon (meters, integer)
   !     HABSR  - average absolute height of right side vegetation polygon (meters, integer)
   !     HDEML  - average height of left side vegetation polygon in reference to
   !              stream surface (meters, integer)
   !     HDEMR  - average height of right side vegetation polygon in reference to
   !              stream surface (meters, integer)
   !     DENL   - average density of left side vegetation canopy (-) (0-1)
   !     DENR   - average density of right side vegetation canopy (-) (0-1)
   !     ERRFG  - error flag (-) =0 if no errors; =1 if error(s) detected

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: bank, fgcode
   INTEGER :: i, irr, isp, j, nmxhl, nmxhr
   REAL :: mxhl, mxhr, pi

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pi = 3.141592654
   Errfg = 0

   !     read vegetation data, identify the highest forest polygon, and
   !     compute the vegetation shade angles and sky openness

   !     loop of SSPs
   DO i = 1, Nssp
      Nvpl(i) = 0
      Nvpr(i) = 0
      mxhl = 0.0
      mxhr = 0.0
      nmxhl = 0
      nmxhr = 0

      !       loop of polygons
      Loop_2_1: DO j = 1, Mxpl * 2
         READ(Vegfl, 99001, ERR=100, END=99999) irr, isp, bank, fgcode

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(2I4, 2(1X, a1))
         IF (isp == (i + 1)) THEN
            !           next SSP
            BACKSPACE(Vegfl)
            EXIT Loop_2_1
         END IF

         IF (irr/=Rchno .OR. isp/=i) GOTO 100

         IF (fgcode == "F") THEN
            !           forest polygon - process
            BACKSPACE(Vegfl)

            IF (bank == "L") THEN
               !             left bank
               Nvpl(i) = Nvpl(i) + 1
               READ(Vegfl, 99002, ERR=100) Disl(i, Nvpl(i)), Widl(i, Nvpl(i)), Habsl(i, Nvpl(i)), &
                     & Hdeml(i, Nvpl(i)), Denl(i, Nvpl(i))
               IF (mxhl < Hdeml(i, Nvpl(i))) THEN
                  mxhl = Hdeml(i, Nvpl(i))
                  nmxhl = Nvpl(i)
               END IF
            END IF
            !
            IF (bank == "R") THEN
               Nvpr(i) = Nvpr(i) + 1
               READ(Vegfl, 99002, ERR=100) Disr(i, Nvpr(i)), Widr(i, Nvpr(i)), Habsr(i, Nvpr(i)), &
                     & Hdemr(i, Nvpr(i)), Denr(i, Nvpr(i))
               IF (mxhr < Hdemr(i, Nvpr(i))) THEN
                  mxhr = Hdemr(i, Nvpr(i))
                  nmxhr = Nvpr(i)
               END IF
            END IF

         ELSE IF (fgcode == "G" .OR. fgcode == "X") THEN
            !           gap polygon - anything needed?
         END IF

         !thj          GO TO 30
      END DO Loop_2_1

      !         error
      IF (nmxhl == 0 .OR. nmxhl > Mxpl .OR. nmxhr == 0 .OR. nmxhr > Mxpl) GOTO 100
      IF (Disl(i, nmxhl) == 0) Disl(i, nmxhl) = 1
      Vsal(i) = atan(mxhl / Disl(i, nmxhl))
      IF (Disr(i, nmxhr) == 0) Disr(i, nmxhr) = 1
      Vsar(i) = atan(mxhr / Disr(i, nmxhr))
      Skop(i) = (pi - max(Tsal(i), Vsal(i)) - max(Tsar(i), Vsar(i))) / pi

   END DO

   RETURN

   !     error on read - one of the following occurred:
   !       error reading a number
   !       end of file before number of sample points (NSSP)
   !       incorrect sample point ID number (must be in numerical order)
   !       incorrect RCHRES ID number
   100 Errfg = 1
   99002 FORMAT(20X, 4I6, g6.0)

   !     completed processing

   99999 END SUBROUTINE rveg


SUBROUTINE shadeh(Srad)
   USE hspf_scratch_crhsh, ONLY: &
         day, &
         dayfg, &
         dec, &
         denl, &
         denr, &
         df, &
         disl, &
         disr, &
         dlt1, &
         dsolar, &
         habsl, &
         habsr, &
         hdeml, &
         hdemr, &
         hfdlt, &
         hr, &
         jday, &
         latrad, &
         mon, &
         mxpl, &
         mxsp, &
         nssp, &
         nvpl, &
         nvpr, &
         shdfac, &
         skop, &
         so, &
         solrad, &
         tsa, &
         twid, &
         uunits, &
         widl, &
         widr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute stream shading based on topographic features and vegetation.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(INOUT) :: Srad

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SRAD   - radiation absorbed by stream

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- SCRTCH, VERSION HTRCH1 + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(12), SAVE :: ndm

   !  + + + LOCAL VARIABLES + + +
   REAL :: cc, hradb, hradd, hradg, kt, lha, radeh, rr, rrsq, ss, tt, twidm
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL shdclc

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(2I4, 2I8, 17X, 12I3)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DATA ndm/31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31/

   IF (DAyfg == 1) THEN
      !       compute the Julian day
      JDay = 0
      IF (MOn/=1) THEN
         DO i = 1, MOn - 1
            JDay = JDay + ndm(i)
         END DO
      END IF
      JDay = JDay + DAy

      DEc = 0.40928 * cos(0.01721 * (172.0 - JDay))
      ss = sin(LAtrad) * sin(DEc)
      cc = cos(LAtrad) * cos(DEc)
      tt = -ss / cc
      HFdlt = 57.29578 * acos(tt) / 15.0
      rr = 1.0 + 0.017 * cos(0.01721 * (186.0 - JDay))
      rrsq = rr * rr
      !       RADEI= (2.0*2.0*HFDLT*60.)/RRSQ (RADEI is never used)
      lha = 0.261873 * HFdlt
      radeh = (458.36624 * 2.0 * cc * (sin(lha) - lha * cos(lha))) / rrsq
      !       RADEH= (458.36624*2.0*(LHA*SS + CC*SIN(LHA)))/RRSQ
      !       divide daily global radiation into beam and diffuse
      kt = DSolar / radeh
      DF = 0.938 + 1.071 * kt - 5.146 * kt**2 + 2.982 * kt**3 - (0.009 - 0.078 * kt) * sin( &
            0.017214 * (JDay - 40))
      IF (DF > 1.0) DF = 1.0
   END IF

   !     dis-aggregate current time step radiation into beam and diffuse
   hradg = SOlrad
   IF (DF >= 1.0) THEN
      hradd = hradg
      hradb = 0.0
   ELSE
      hradd = DF * hradg
      hradb = hradg - hradd
   END IF

   !     compute standard sunrise and sunset hour (not needed)
   !     IRIS= INT(12. - HFDLT + DLT1) + 1
   !     ISET= INT(12. + HFDLT + DLT1) + 1

   !     if necessary, convert TWID to meters
   twidm = TWid
   IF (UUnits == 1) twidm = TWid * 0.3048

   CALL shdclc(twidm, HR, DLt1, LAtrad, DEc, NSsp, MXSP, MXPL, TSa, SO, NVpl, NVpr, DIsl, DIsr, &
         & WIdr, WIdl, HAbsl, HAbsr, HDeml, HDemr, DEnl, DEnr, SKop, hradg, hradd, hradb, &
         & Srad, SHdfac)

END SUBROUTINE shadeh


SUBROUTINE shdclc(Twid, Hr, Dlt1, Latrad, Dec, Nssp, Mxsp, Mxpl, Tsa, So, Nvpl, Nvpr, Disl, Disr, &
      & Widr, Widl, Habsl, Habsr, Hdeml, Hdemr, Denl, Denr, Skop, Hradg, Hradd, Hradb, &
      & Radshd, Shdfac)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compute shading factor for current time based on computations
   !     in David Chen's SHADE program.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Twid
   INTEGER, INTENT(IN) :: Hr
   REAL, INTENT(IN) :: Dlt1
   REAL, INTENT(IN) :: Latrad
   REAL, INTENT(IN) :: Dec
   INTEGER, INTENT(IN) :: Nssp
   INTEGER, INTENT(IN) :: Mxsp
   INTEGER, INTENT(IN) :: Mxpl
   INTEGER, INTENT(IN), DIMENSION(Mxsp, 12) :: Tsa
   REAL, INTENT(IN), DIMENSION(Mxsp) :: So
   INTEGER, INTENT(IN), DIMENSION(Mxsp) :: Nvpl
   INTEGER, INTENT(IN), DIMENSION(Mxsp) :: Nvpr
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Disl
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Disr
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Widr
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Widl
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Habsl
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Habsr
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Hdeml
   INTEGER, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Hdemr
   REAL, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Denl
   REAL, INTENT(IN), DIMENSION(Mxsp, Mxpl) :: Denr
   REAL, INTENT(IN), DIMENSION(Mxsp) :: Skop
   REAL, INTENT(IN) :: Hradg
   REAL, INTENT(IN) :: Hradd
   REAL, INTENT(IN) :: Hradb
   REAL, INTENT(OUT) :: Radshd
   REAL, INTENT(OUT) :: Shdfac

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TWID   - top width of stream (m)
   !     HR     - hour of day
   !     DLT1   - time difference between standard and local times (hours)
   !     LATRAD - latitude (radians)
   !     DEC    - solar declination (radians)
   !     NSSP   - number of stream sample points in RCHRES
   !     MXSP   - maximum number of SSP's
   !     MXPL   - maximum number of polygons per SSP on each side of stream
   !     TSA    - topographic shade angles in 12 directions (degrees, integer)
   !     SO     - stream orientation (radians)
   !     NVPL   - number of vegetation polygons on left bank
   !     NVPR   - number of vegetation polygons on right bank
   !     DISL   - distance from left edge of stream to vegetation polygon (meters, integer)
   !     DISR   - distance from right edge of stream to vegetation polygon (meters, integer)
   !     WIDL   - width of vegetation polygon on left side of stream (meters, integer)
   !     WIDR   - width of vegetation polygon on right side of stream (meters, integer)
   !     HABSL  - average absolute height of left side vegetation polygon (meters, integer)
   !     HABSR  - average absolute height of right side vegetation polygon (meters, integer)
   !     HDEML  - average height of left side vegetation polygon in reference to
   !              stream surface (meters, integer)
   !     HDEMR  - average height of right side vegetation polygon in reference to
   !              stream surface (meters, integer)
   !     DENL   - average density of left side vegetation canopy (-) (0-1)
   !     DENR   - average density of right side vegetation canopy (-) (0-1)
   !     SKOP   - sky openness (-) (0 - 1)
   !     HRADG  - input radiation for current time step (langleys)
   !     HRADD  - diffuse radiation for current time step (langleys)
   !     HRADB  - beam radiation for current time step (langleys)
   !     RADSHD - radiation absorbed by stream after shading (langleys)
   !     SHDFAC - effective shading factor - fraction of incident global radiation not absorbed(-)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: acden, aldo, alt, altdeg, avepl, az, az1, az2, azdeg, coszen, denmax, frcshd, hfcv, &
         & hmin, lamda, lha, loh, ovhshd, pi, plmax, plmin, radbsp, raddsp, sinaz, sinfac, sosp, &
         & temp, tsaz, vegshd, zen, zendeg
   REAL, DIMENSION(Mxpl) :: den, dis, habs, hdem, shdden, shdwid, wid
   INTEGER :: ib, isp, j, jmax, k, k1, k2, l, naz, ncb, nvp
   CHARACTER(1) :: swbk

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   pi = 3.141592654
   Radshd = 0.0

   !     compute solar zenith and azimuth at the middle of current hour
   IF (Hr < 12) lha = (Hr + 12 - Dlt1 - 0.5) * 0.26180
   IF (Hr >= 12) lha = (Hr - 12 - Dlt1 - 0.5) * 0.26180
   coszen = sin(Latrad) * sin(Dec) + cos(Latrad) * cos(Dec) * cos(lha)
   IF (coszen > 1.0) coszen = 1.0
   IF (coszen < -1.0) coszen = -1.0
   zen = acos(coszen)
   IF (zen > 0.5 * pi) zen = 0.5 * pi
   alt = 0.5 * pi - zen
   IF (alt <= 0.0) alt = 0.0
   sinaz = cos(Dec) * sin(lha) / cos(alt)
   IF (sinaz > 1.0) sinaz = 1.0
   IF (sinaz < -1.0) sinaz = -1.0
   az = asin(sinaz) + pi
   zendeg = zen * 180.0 / pi
   altdeg = alt * 180.0 / pi
   azdeg = az * 180.0 / pi

   !     compute albedo of water surface for beam radiation
   IF (zendeg <= 80.0) THEN
      aldo = 0.091 / cos(zen) - 0.0386
   ELSE IF (zendeg > 80.0) THEN
      aldo = 0.0515 * zendeg - 3.635
   END IF

   !     river sample point loops
   DO isp = 1, Nssp

      !       first component: beam-direct normal radiation
      naz = int(azdeg / 30.0)
      az1 = azdeg - naz * 30.0
      az2 = 30.0 - az1
      k1 = naz + 1
      k2 = naz + 2
      IF (k2 == 13) k2 = 1
      tsaz = (az1 * Tsa(isp, k1) + az2 * Tsa(isp, k2)) / 30.0
      sosp = So(isp)

      !       sunbeam parallel to the stream - no vegetation shade
      IF (az == sosp .OR. az == (sosp + 1.5708)) THEN
         frcshd = 0.0
         GOTO 50
      END IF
      !       sunbeam can not pass the mountain ridge - topographic shade
      IF (altdeg <= tsaz) GOTO 100

      !       no topographic shade, sunbeam reaches the valley, estimate
      !       vegetation shade

      !       identify the sunward bank
      IF (sosp <= 1.5708) THEN
         IF (az < sosp .OR. az > (sosp + 1.5708)) THEN
            swbk = "L"
         ELSE IF (az < sosp .AND. az < (sosp + 1.5708)) THEN
            swbk = "R"
         END IF
      END IF
      IF (sosp > 1.5708) THEN
         IF (az > (sosp - 1.5708) .AND. az < sosp) THEN
            swbk = "L"
         ELSE IF (az > sosp .OR. az < (sosp - 1.5708)) THEN
            swbk = "R"
         END IF
      END IF

      IF (swbk == "L") THEN
         nvp = Nvpl(isp)
         IF (nvp == 0) THEN
            frcshd = 0.0
            GOTO 50
         END IF
         DO k = 1, nvp
            dis(k) = Disl(isp, k)
            wid(k) = Widl(isp, k)
            habs(k) = Habsl(isp, k)
            hdem(k) = Hdeml(isp, k)
            den(k) = Denl(isp, k) * 0.01
         END DO
      ELSE IF (swbk == "R") THEN
         nvp = Nvpr(isp)
         IF (nvp == 0) THEN
            frcshd = 0.0
            GOTO 50
         END IF
         DO k = 1, nvp
            dis(k) = Disr(isp, k)
            wid(k) = Widr(isp, k)
            habs(k) = Habsr(isp, k)
            hdem(k) = Hdemr(isp, k)
            den(k) = Denr(isp, k) * 0.01
         END DO
      END IF

      !       indentify and characterize shade-contributing buffers
      ncb = 0
      sinfac = abs(sin(abs(az - sosp)))
      DO ib = 1, nvp
         IF (dis(ib) <= 0.0) dis(ib) = 1.0
         hmin = dis(ib) * tan(alt) / sinfac
         IF (hdem(ib) > hmin) THEN
            !           buffer high enough to contribute shade
            ncb = ncb + 1
            !           compute effective shade width (perpendicular to the stream)
            !           using Quigley's equation
            shdwid(ncb) = hdem(ib) * sinfac / tan(alt) - dis(ib)
            IF (shdwid(ncb) < 0.0) shdwid(ncb) = 0.0
            IF (shdwid(ncb) > Twid) shdwid(ncb) = Twid
            !           compute actual shade density using Beer's law
            !           first, compute extinction coefficient
            lamda = -log(1 - den(ib)) / habs(ib)
            !           second, compute average path length of sunbeam
            plmax = min(shdwid(ncb), wid(ib)) / (sinfac * cos(alt))
            hfcv = (Twid + dis(ib)) * tan(alt) / sinfac
            IF (hdem(ib) <= hfcv) THEN
               plmin = 0.0
            ELSE
               plmin = Twid / (sinfac * cos(alt))
            END IF
            IF (plmin > plmax) plmin = plmax
            avepl = (plmax + plmin) / 2.0
            IF (avepl > 30.0) avepl = 30.0
            !           third, compute shade density
            shdden(ncb) = 1.0 - exp(-avepl * lamda)
            !           shdden(ncb)= den(ib)
            !           buffer not high enough to contribute shade
         END IF
      END DO
      !       sorting of shades based on width in increasing order
      DO ib = 1, ncb - 1
         l = ib + 1
         DO j = l, ncb
            IF ((shdwid(ib) - shdwid(j)) > 0.0) THEN
               temp = shdwid(ib)
               shdwid(ib) = shdwid(j)
               shdwid(j) = temp
               temp = shdden(ib)
               shdden(ib) = shdden(j)
               shdden(j) = temp
            END IF
         END DO
      END DO
      !       compute accumulated vegetation shade of all contributing buffers
      vegshd = 0.0
      DO ib = 1, ncb
         denmax = shdden(ib)
         jmax = ib
         DO j = ib, ncb
            IF (denmax < shdden(j)) THEN
               denmax = shdden(j)
               jmax = j
            END IF
         END DO
         acden = 0
         DO k = ib, ncb
            IF (k/=jmax) THEN
               acden = acden + 0.2 * shdden(k)
            ELSE IF (k == jmax) THEN
               acden = acden + shdden(k)
            END IF
         END DO
         IF (acden > 1.0) acden = 1.0
         IF (ib == 1) THEN
            vegshd = vegshd + shdwid(ib) * acden
         ELSE
            vegshd = vegshd + (shdwid(ib) - shdwid(ib - 1)) * acden
         END IF
      END DO
      !       shade contributed by overhanging canopy
      loh = 0.1 * habs(1) - (dis(1) + 2.0)
      IF (loh > 0.0) THEN
         IF (loh >= Twid) ovhshd = Twid * den(1)
         IF (loh < Twid) ovhshd = loh * den(1)
         !         shaded fraction of stream surface
      END IF
      frcshd = (vegshd + ovhshd) / Twid
      IF (frcshd > 1.0) frcshd = 1.0
      !       direct-horizontal beam radiation after shaded
      50 radbsp = (1.0 - frcshd) * Hradb
      !       direct beam radiation absorded by water
      radbsp = radbsp * (1.0 - aldo)

      !       second component: diffuse radiation
      100 raddsp = 0.91 * Skop(isp) * Hradd

      !       total radiation: beam plus diffuse
      Radshd = Radshd + radbsp + raddsp

      radbsp = 0.0
      raddsp = 0.0

      !       close river sample point loop
   END DO

   !     calculate mean flux of radiation for the whole RCHRES
   Radshd = Radshd / Nssp

   !     compute solar factor and effective shading
   !     HRADG= HRADB + HRADD  (not needed - input by user)
   IF (Hradg <= 0.0) THEN
      Shdfac = 1.0
   ELSE
      Shdfac = 1.0 - Radshd / Hradg
   END IF

END SUBROUTINE shdclc
