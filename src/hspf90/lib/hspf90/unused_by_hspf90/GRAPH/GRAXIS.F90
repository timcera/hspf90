!

SUBROUTINE tmaxis(Xlen, Ymlen, Alen, Sizel, Ncrv, Tstep, Tunits, Sdatim, Edatim, Dtype, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncrv
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ymlen
   REAL, INTENT(IN) :: Alen
   REAL, INTENT(IN) :: Sizel
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Tstep
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Tunits
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(6) :: Edatim
   INTEGER, INTENT(IN), DIMENSION(Ncrv) :: Dtype
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(6) :: dt
   INTEGER :: flg1, flg2, i, k, l1, l5, ndays, npts, tmp, tsmin, tstype, tumin
   EXTERNAL cmptim, dyaxis, gschup, miaxis, moaxis, timdif, yraxis
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine selects which time axis routine to call based
   !     on the time step and number of values to plot.  It calls
   !     routines for annual, monthly, daily, or minute data.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YMLEN  - length of main Y-axis, in world coordinates
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot
   !     SIZEL  - height of lettering, in world coordinates
   !     NCRV   - number of curves
   !     TSTEP  - time step in TUNITS units
   !     TUNITS - time units code
   !              1 - seconds     5 - months
   !              2 - minutes     6 - years
   !              3 - hours       7 - centuries
   !              4 - days
   !     SDATIM - start date (yr,mo,dy,hr,mn,sc)
   !     EDATIM - end date (yr,mo,dy,hr,mn,sc)
   !     DTYPE  - type of time series (1-point, 2-mean)
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l5 = 5
   l1 = 1
   CALL gschup(0.0, 1.0)
   !     determine if any time series are point
   tstype = 1
   DO i = 1, Ncrv
      IF (Dtype(i) == 2) tstype = 2
   END DO
   !     determine minimum time units
   tumin = Tunits(1)
   tsmin = Tstep(1)
   IF (Ncrv > 1) THEN
      DO k = 2, Ncrv
         CALL cmptim(tumin, tsmin, Tunits(k), Tstep(k), flg1, flg2)
         IF (flg2 == 2) THEN
            !           found shorter time interval
            tumin = Tunits(k)
            tsmin = Tstep(k)
         END IF
      END DO
   END IF

   IF (tumin == 2 .AND. tsmin == 1440) THEN
      !       daily time step
      tumin = 4
      tsmin = 1
   END IF
   IF (tumin == 3) THEN
      !       convert hour to minutes
      tumin = 2
      tsmin = 60 * tsmin
   END IF

   IF (tumin == 2) THEN
      !       check case of several months with short time interval
      CALL timdif(Sdatim, Edatim, l5, l1, tmp)
      IF (tmp >= 3) THEN
         tumin = 4
         tsmin = 1
      END IF
   END IF

   DO i = 1, 6
      dt(i) = Sdatim(i)
   END DO

   CALL timdif(Sdatim, Edatim, 4, l1, ndays)
   IF (Sdatim(3) == 1 .AND. Sdatim(4) == 24) ndays = ndays + 1

   IF (tumin == 5) THEN
      !       NPTS must be number of months not n-month time steps
      CALL timdif(Sdatim, Edatim, tumin, l1, npts)
   ELSE
      CALL timdif(Sdatim, Edatim, tumin, tsmin, npts)
   END IF

   IF (tumin > 5) THEN
      !       annual data
      CALL yraxis(Xlen, Ymlen, npts, Sizel, dt(1), Alen, tstype, Botom)
   ELSE IF (tumin > 4) THEN
      !       monthly data
      CALL moaxis(Xlen, Ymlen, npts, Sizel, Alen, dt(1), dt(2), ndays, tstype, Botom)
   ELSE IF (tumin > 3) THEN
      !       daily data
      CALL dyaxis(Xlen, Ymlen, ndays, Sizel, Alen, dt(1), dt(2), dt(3), Botom)
   ELSE
      !       hourly or min data
      CALL miaxis(Xlen, Ymlen, tsmin, npts, Sizel, Sdatim, Alen, Botom)
   END IF

END SUBROUTINE tmaxis


SUBROUTINE miaxis(Xlen, Ylen, Tsmin, Npts, Sizel, Sdatim, Alen, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ylen
   INTEGER, INTENT(IN) :: Tsmin
   INTEGER, INTENT(IN) :: Npts
   REAL, INTENT(IN) :: Sizel
   INTEGER, INTENT(IN), DIMENSION(6) :: Sdatim
   REAL, INTENT(IN) :: Alen
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1), DIMENSION(4) :: c1
   CHARACTER(4) :: chour
   CHARACTER(18) :: cstr
   INTEGER :: cumm, dd, i, i2, ihv, inth, intv, iopt, j, just, len, mpin, myrflg, olen, pass2, &
         & tbflg, ub
   INTEGER, EXTERNAL :: daymon
   INTEGER, DIMENSION(6) :: dchk, dt
   REAL :: dpin, fract, inpd, space, xinc, xp, xpos, ypos, yposmx
   CHARACTER(1), DIMENSION(12), SAVE :: m
   CHARACTER(4), DIMENSION(12), SAVE :: mon
   REAL, DIMENSION(2) :: x, y
   EXTERNAL angtx, angtxa, datnxt, dtstrg, gpl, hvxlin, ichour, intchr, tmtics
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     for time steps less than one day
   !     This routine costructs a horizontal time-axis using
   !     hour/minutes.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     TSMIN  - timestep, in minutes
   !     NPTS   - number of intervals to plot
   !     SIZEL  - height of lettering, in world coordinates
   !     SDATIM - start date (yr,mo,dy,hr,mn,sc)
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA mon/"JAN ", "FEB ", "MAR ", "APR ", "MAY ", "JUNE", "JULY", "AUG ", "SEPT", "OCT ", &
         & "NOV ", "DEC "/
   DATA m/"J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"/

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   DO i = 1, 6
      dt(i) = Sdatim(i)
   END DO

   mpin = int(real(Tsmin * Npts) / Xlen)
   !     minutes per inch
   dpin = real(mpin) / 1440.0
   !     days per inch
   xinc = Xlen / real(Npts)
   cumm = 0

   !     draw bottom and top lines of axes
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   !     check spacing
   dchk(1) = 1999
   dchk(2) = 9
   dchk(3) = 30
   dchk(4) = 0
   dchk(5) = 0
   dchk(6) = 0
   iopt = 2
   !     compute inches per day
   inpd = 1.0 / dpin
   CALL dtstrg(dchk, iopt, inpd, Sizel, len, cstr)

   IF (len <= 10) THEN
      !       can't fit y/m/d under 1 day, so just put day and
      !       label month/year for each month if space,
      !       usually more than 1 day per inch
      IF (dpin < 3) THEN
         !         print every day
         dd = 1
      ELSE IF (dpin < 6) THEN
         !         print every other day
         dd = 2
      ELSE IF (dpin < 15) THEN
         dd = 5
      ELSE IF (dpin < 30) THEN
         dd = 10
      ELSE
         dd = 99
      END IF

      myrflg = 0
      pass2 = 0
      yposmx = -5.0
      DO i = 1, Npts
         !         increment time
         ub = 1
         CALL datnxt(Tsmin, ub, dt)
         xp = real(i) * xinc
         cumm = cumm + 1
         IF ((dt(4) == 24 .AND. dt(5) == 0 .AND. dt(3) == daymon(dt(1), dt(2))) .OR. i == Npts) THEN
            !           label with month and year
            space = real(cumm) * xinc
            iopt = 1
            CALL dtstrg(dt, iopt, space, Sizel, len, cstr)
            IF (space > 9.0 * Sizel) THEN
               !             enough space for printing the month/year
               iopt = 1
               CALL dtstrg(dt, iopt, space, Sizel, len, cstr)
               xpos = xp - 0.5 * space - 0.5 * anglen(len, cstr)
               ypos = -3.5 * Sizel
               ihv = 1
               CALL angtx(xpos, ypos, cstr, ihv)
               myrflg = 1
            ELSE IF (space > 4.0 * Sizel) THEN
               !             put abbreviated month
               len = 4
               xpos = xp - 0.5 * space - 0.5 * anglen(len, mon(dt(2)))
               ypos = -3.5 * Sizel
               ihv = 1
               CALL angtx(xpos, ypos, mon(dt(2)), ihv)
            ELSE IF (space > Sizel) THEN
               !             just put month character
               len = 1
               xpos = xp - 0.5 * space - 0.5 * anglen(len, m(dt(2)))
               ypos = -3.5 * Sizel
               ihv = 1
               CALL angtx(xpos, ypos, m(dt(2)), ihv)
            END IF

            IF (dt(2) == 12 .OR. i == Npts) THEN
               !             write year if needed
               IF (myrflg == 0 .AND. pass2 == 1) THEN
                  !               did not use year month on one line
                  len = 4
                  just = 1
                  IF (365.0 / dpin < xp) THEN
                     !                 there is a full year on the plot
                     CALL intchr(dt(1), len, just, olen, c1)
                     xpos = xp - 0.5 * 365.0 / dpin - 0.5 * anglen(len, c1)
                     ypos = -5.0 * Sizel
                     ihv = 1
                     CALL angtxa(xpos, ypos, len, c1, ihv)
                     yposmx = -6.5
                  ELSE IF (3.5 * Sizel < xp) THEN
                     !                 room for partial year
                     CALL intchr(dt(1), len, just, olen, c1)
                     xpos = xp - 0.5 * xp - 0.5 * anglen(len, c1)
                     ypos = -5.0 * Sizel
                     ihv = 1
                     CALL angtxa(xpos, ypos, len, c1, ihv)
                     yposmx = -6.5
                     !               ELSE
                     !                 no room for year
                  END IF
               END IF
            END IF

            IF (i > 1 .AND. i < Npts) THEN
               !             put month mark if not beginning or end
               x(1) = xp
               y(1) = -2.0 * Sizel
               x(2) = xp
               y(2) = -4.0 * Sizel
               CALL gpl(i2, x, y)
            END IF
            cumm = 0
            pass2 = 1
            fract = 0.75
            CALL tmtics(xp, Ylen, Sizel, fract, Alen)
         END IF

         IF (dt(4) == 12 .AND. dt(5) == 0 .AND. dd == 1) THEN
            !           print day between tics
            xpos = xp - Sizel
            IF (dt(3) < 10) xpos = xp - 0.5 * Sizel
            ypos = -1.5 * Sizel
            just = 1
            len = 4
            CALL intchr(dt(3), len, just, olen, c1)
            ihv = 1
            CALL angtxa(xpos, ypos, olen, c1, ihv)
         ELSE IF (dt(4) == 24 .AND. dt(5) == 0 .AND. mod(dt(3), dd) == 0) THEN
            fract = 0.5
            CALL tmtics(xp, Ylen, Sizel, fract, Alen)
            IF (dd > 1) THEN
               !             print day on tics
               just = 1
               len = 4
               CALL intchr(dt(3), len, just, olen, c1)
               xpos = xp - 0.5 * anglen(olen, c1)
               ypos = -1.5 * Sizel
               ihv = 1
               CALL angtxa(xpos, ypos, olen, c1, ihv)
            END IF
         END IF

      END DO

      !       write title on axis.
      xpos = Xlen / 2.0 - Sizel * 6.0
      ypos = yposmx * Sizel
      ihv = 1
      CALL angtx(xpos, ypos, "TIME, IN DAYS", ihv)

   ELSE
      !       can fit y/m/d under each day, usually
      !       when 1 day is greater then 1 inches.
      !       compute frequency of minute tics if any
      intv = 999
      inth = 1
      IF (mpin > 720) THEN
         inth = 12
      ELSE IF (mpin > 360) THEN
         inth = 6
      ELSE IF (mpin > 180) THEN
         inth = 4
      ELSE IF (mpin > 90) THEN
         inth = 2
      ELSE IF (mpin > 40) THEN
         inth = 1
      ELSE IF (mpin > 30) THEN
         !         use minute tics
         intv = 30
      ELSE IF (mpin > 20) THEN
         intv = 15
      ELSE IF (mpin > 10) THEN
         intv = 10
      ELSE IF (mpin > 5) THEN
         intv = 5
      ELSE IF (mpin > 3) THEN
         intv = 2
      ELSE
         intv = 1
      END IF

      !       put hour label at first tic
      xp = 0.0
      IF (dt(5) == 0 .AND. mod(dt(4), inth) == 0) THEN
         !         print hour.
         fract = 0.75
         CALL tmtics(xp, Ylen, Sizel, fract, Alen)
         xpos = xp - 1.6 * Sizel
         ypos = -2.0 * Sizel
         CALL ichour(dt(4) * 100, chour)
         ihv = 1
         CALL angtx(xpos, ypos, chour, ihv)
      ELSE IF (mod(dt(5), intv) == 0 .AND. intv/=999) THEN
         !         print minute
         fract = 0.5
         CALL tmtics(xp, Ylen, Sizel, fract, Alen)
         xpos = xp - 1.6 * Sizel
         ypos = -2.0 * Sizel
         j = 100 * dt(4) + dt(5)
         CALL ichour(j, chour)
         ihv = 1
         CALL angtx(xpos, ypos, chour, ihv)
      END IF

      DO i = 1, Npts
         !         increment time.
         ub = 1
         CALL datnxt(Tsmin, ub, dt)
         xp = real(i) * xinc
         cumm = cumm + 1
         IF ((dt(4) == 24 .AND. dt(5) == 0) .OR. (i == Npts)) THEN
            !           label the day
            space = real(cumm) * xinc
            iopt = 2
            CALL dtstrg(dt, iopt, space, Sizel, len, cstr)
            IF (space > real(len) * Sizel) THEN
               !             enough space for printing the month,day,year
               xpos = xp - 0.5 * space - 0.5 * anglen(len, cstr)
               ypos = -4.0 * Sizel
               ihv = 1
               CALL angtx(xpos, ypos, cstr, ihv)
            END IF
            IF (i > 1 .AND. i < Npts) THEN
               !             put day mark if not beginning or end
               x(1) = xp
               y(1) = -2.5 * Sizel
               x(2) = xp
               y(2) = -4.5 * Sizel
               CALL gpl(i2, x, y)
            END IF
            cumm = 0
         END IF
         IF (dt(5) == 0 .AND. mod(dt(4), inth) == 0) THEN
            !           print hour.
            fract = 0.75
            CALL tmtics(xp, Ylen, Sizel, fract, Alen)
            xpos = xp - 1.6 * Sizel
            ypos = -2.0 * Sizel
            CALL ichour(dt(4) * 100, chour)
            ihv = 1
            CALL angtx(xpos, ypos, chour, ihv)
         ELSE IF (mod(dt(5), intv) == 0 .AND. intv/=999) THEN
            !           print minute
            fract = 0.5
            CALL tmtics(xp, Ylen, Sizel, fract, Alen)
            xpos = xp - 1.6 * Sizel
            ypos = -2.0 * Sizel
            j = 100 * dt(4) + dt(5)
            CALL ichour(j, chour)
            ihv = 1
            CALL angtx(xpos, ypos, chour, ihv)
         END IF

      END DO

      !       write title on axis.
      xpos = Xlen / 2.0 - 6.0 * Sizel
      ypos = -6.5 * Sizel
      ihv = 1
      CALL angtx(xpos, ypos, "TIME, IN HOURS", ihv)
   END IF

   Botom = ypos

END SUBROUTINE miaxis


SUBROUTINE dyaxis(Xlen, Ylen, Npts, Sizel, Alen, Ly, Lm, Ld, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   INTEGER, INTENT(IN) :: Npts
   REAL :: Sizel
   REAL :: Alen
   INTEGER, INTENT(INOUT) :: Ly
   INTEGER, INTENT(INOUT) :: Lm
   INTEGER, INTENT(INOUT) :: Ld
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   REAL :: avail, clen, fract, inpdy, inpmo, inpyr, need, space, xp, xpos, ypos, yposdy, yposmo, &
         & yposyr
   CHARACTER(1), DIMENSION(4) :: c1
   INTEGER :: cn, cumm, dpm, i, i1, i12, i2, i4, ihv, ild, ilm, ily, just, len, olen, tbflg, ychk
   INTEGER, EXTERNAL :: daymon
   INTEGER, DIMENSION(12), SAVE :: llen, slen
   CHARACTER(1), DIMENSION(12), SAVE :: m
   CHARACTER(4), DIMENSION(12), SAVE :: mon
   CHARACTER(9), DIMENSION(12), SAVE :: month
   LOGICAL :: prtdy, prtmo
   REAL, DIMENSION(2) :: x, y
   EXTERNAL angtx, angtxa, gpl, gschh, hvxlin, intchr, tmtics
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws the time axis using days, months and
   !     years.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or length of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     NPTS   - number of days
   !     SIZEL  - height of lettering, in world coordinates
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot
   !     LY     - year
   !     LM     - month
   !     LD     - day
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA month/"JANUARY  ", "FEBRUARY ", "MARCH    ", "APRIL    ", "MAY      ", "JUNE     ", &
         &"JULY     ", "AUGUST   ", "SEPTEMBER", "OCTOBER  ", "NOVEMBER ", "DECEMBER "/
   DATA llen/7, 8, 5, 5, 3, 4, 4, 6, 9, 7, 8, 8/
   DATA mon/"JAN ", "FEB ", "MAR ", "APR ", "MAY ", "JUNE", "JULY", "AUG ", "SEPT", "OCT ", &
         & "NOV ", "DEC "/
   DATA slen/3, 3, 3, 3, 3, 4, 4, 3, 4, 3, 3, 3/
   DATA m/"J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i4 = 4
   i12 = 12
   ily = Ly
   ilm = Lm
   ild = Ld

   !     inches per day
   inpdy = Xlen / real(Npts)
   !     inches per month
   inpmo = 30.0 * inpdy
   !     inches per year
   inpyr = 365.0 * inpdy
   !     offset if days numbered on axis, and flag for tics
   prtdy = .TRUE.
   !     CN is frequency of days on axis label
   IF (inpmo > 100.0 * Sizel) THEN
      cn = 1
   ELSE IF (inpmo > 50.0 * Sizel) THEN
      cn = 2
   ELSE IF (inpmo > 24 * Sizel) THEN
      cn = 5
   ELSE IF (inpmo > 10.0 * Sizel) THEN
      cn = 10
   ELSE IF (inpmo > 7.0 * Sizel) THEN
      cn = 15
   ELSE
      !       no days will be printed
      cn = 32
      prtdy = .FALSE.
   END IF

   !     set year labels every 1, 2, 5, 10, 20, ...years
   just = 0
   len = 4
   CALL intchr(Ly, len, just, olen, c1)
   ychk = int(1.25 * anglen(i4, c1) / inpyr) + 1
   IF (ychk == 4 .OR. ychk == 3) ychk = 5
   IF (ychk > 5) ychk = ((ychk - 1) / 10) * 10 + 10

   !     set conditions and positions for axis labels
   IF (inpyr > 1.1 * anglen(i12, m)) THEN
      prtmo = .TRUE.
   ELSE
      prtmo = .FALSE.
   END IF
   IF (prtdy) THEN
      yposdy = -1.25 * Sizel
      yposmo = -2.75 * Sizel
      yposyr = -4.75 * Sizel
   ELSE IF (prtmo) THEN
      yposdy = 0.0
      yposmo = -1.5 * Sizel
      yposyr = -3.5 * Sizel
   ELSE
      yposdy = 0.0
      yposmo = 0.0
      yposyr = -2.0 * Sizel
   END IF

   !     draw axes lines across bottom and top
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   Ld = Ld - 1
   cumm = 0
   DO i = 1, Npts
      Ld = Ld + 1
      IF (Ld > daymon(Ly, Lm)) THEN
         Lm = Lm + 1
         Ld = 1
         IF (Lm > 12) THEN
            Ly = Ly + 1
            Lm = 1
         END IF
      END IF
      xp = real(i) * inpdy

      IF (prtmo) THEN
         !         enough space to put more than just the year
         IF (Ld == daymon(Ly, Lm)) THEN
            !           print end-of-month marker
            fract = 0.75
            CALL tmtics(xp, Ylen, Sizel, fract, Alen)
         END IF
         IF (inpmo >= 5.0 * Sizel) THEN
            IF (Ld == 15) THEN
               !             print month
               IF ((Ly/=ily .OR. Lm/=ilm) .AND. Npts - i >= 13) THEN
                  !               not first or last month so not special case
                  !               note NPTS-I is number of days after the 15th that
                  !               are left in the last month remaining in month,
                  !               15+"13" = 28 in case last month is February
                  IF (inpmo >= 10.0 * Sizel) THEN
                     !                 print month and spell out
                     xpos = xp - 0.5 * anglen(llen(Lm), month(Lm))
                     ypos = yposmo
                     ihv = 1
                     CALL angtx(xpos, ypos, month(Lm), ihv)
                  ELSE
                     !                 use abbreviation
                     xpos = xp - 0.5 * anglen(slen(Lm), mon(Lm))
                     ypos = yposmo
                     ihv = 1
                     CALL angtx(xpos, ypos, mon(Lm), ihv)
                  END IF
               END IF
            END IF

            IF (Ld == daymon(Ly, Lm) .AND. Lm == ilm .AND. Ly == ily) THEN
               !             first month, check for space
               avail = inpdy * real(daymon(Ly, Lm) - ild + 1)
               IF (inpmo >= 10.0 * Sizel) THEN
                  need = anglen(llen(Lm), month(Lm))
               ELSE
                  need = anglen(slen(Lm), mon(Lm))
               END IF
               IF (need < 1.1 * avail) THEN
                  !               print the month
                  xpos = xp - 0.5 * avail - 0.5 * need
                  ypos = yposmo
                  ihv = 1
                  IF (inpmo >= 10.0 * Sizel) THEN
                     CALL angtx(xpos, ypos, month(Lm), ihv)
                  ELSE
                     CALL angtx(xpos, ypos, mon(Lm), ihv)
                  END IF
               END IF
            END IF

            IF (i == Npts .AND. Ld < 28) THEN
               !             last month with less than 28 days to plot
               !             check for space
               avail = inpdy * real(Ld)
               IF (inpmo >= 10.0 * Sizel) THEN
                  need = anglen(llen(Lm), month(Lm))
               ELSE
                  need = anglen(slen(Lm), mon(Lm))
               END IF
               IF (need < 1.1 * avail) THEN
                  !               print the month
                  xpos = xp - 0.5 * avail - 0.5 * need
                  ypos = yposmo
                  ihv = 1
                  IF (inpmo >= 10.0 * Sizel) THEN
                     CALL angtx(xpos, ypos, month(Lm), ihv)
                  ELSE
                     CALL angtx(xpos, ypos, mon(Lm), ihv)
                  END IF
               END IF
            END IF

            IF (prtdy) THEN
               dpm = daymon(Ly, Lm)
               IF (mod(Ld, cn) == 0 .OR. Ld == dpm) THEN
                  !               print every CN-TH day and last day of month
                  xpos = xp - 0.6 * Sizel
                  IF (Ld < 10) xpos = xp - 0.3 * Sizel
                  IF ((dpm - Ld) * inpdy > 2.5 * Sizel .OR. Ld == dpm) THEN
                     !                 enough space for day numbers
                     ypos = yposdy
                     CALL gschh(0.8 * Sizel)
                     just = 1
                     len = 4
                     CALL intchr(Ld, len, just, olen, c1)
                     ihv = 1
                     CALL angtxa(xpos, ypos, olen, c1, ihv)
                     CALL gschh(Sizel)
                     fract = 0.50
                     CALL tmtics(xp, Ylen, Sizel, fract, Alen)
                  END IF
               END IF
            END IF
            !           for real small plots just label with first letter of the month.
         ELSE IF (Ld == 15) THEN
            !             print first letter of the month
            clen = anglen(i1, m(3))
            IF (clen * 1.2 < inpmo .OR. mod(Lm, 2) == 0) THEN
               !               enough room for month character
               xpos = xp - 0.5 * anglen(i1, m(Lm))
               ypos = yposmo
               ihv = 1
               CALL angtx(xpos, ypos, m(Lm), ihv)
            END IF
         END IF
      END IF

      cumm = cumm + 1
      IF ((Lm == 12 .AND. Ld == 31) .OR. (i == Npts)) THEN
         IF (mod(Ly, ychk) == 0) THEN
            !           label the year
            len = 4
            just = 1
            CALL intchr(Ly, len, just, olen, c1)
            IF (real(cumm) * inpdy > 1.25 * anglen(i4, c1) .OR. cumm >= 365) THEN
               !             write year if full year or partial year
               !             with enough space
               space = real(cumm) * inpdy
               xpos = xp - 0.5 * space - 0.5 * anglen(i4, c1)
               ypos = yposyr
               IF (Ly < 2100) THEN
                  !               not "generic" year so plot
                  ihv = 1
                  CALL angtxa(xpos, ypos, olen, c1, ihv)
               END IF
            END IF
         END IF
         IF (i > 1 .AND. i < Npts) THEN
            !           put year mark if not beginning or end
            IF (prtmo) THEN
               !             case where months are labeled, put mark between
               !             years outside the plot
               y(1) = -0.5 * Sizel
               y(2) = yposyr + 0.5 * Sizel
            ELSE
               !             just years labeled, put tics inside
               y(1) = 0.0
               IF (mod(Ly, ychk) == 0) THEN
                  y(2) = 0.75 * Sizel
               ELSE
                  y(2) = 0.5 * Sizel
               END IF
            END IF
            x(1) = xp
            x(2) = xp
            CALL gpl(i2, x, y)
         END IF
         cumm = 0
      END IF
   END DO

   Botom = yposyr

END SUBROUTINE dyaxis


SUBROUTINE moaxis(Xlen, Ylen, Npts, Sizel, Alen, Ly, Lm, Ndays, Tstype, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   INTEGER, INTENT(IN) :: Npts
   REAL :: Sizel
   REAL :: Alen
   INTEGER, INTENT(INOUT) :: Ly
   INTEGER, INTENT(INOUT) :: Lm
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Tstype
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1), DIMENSION(4) :: c1
   INTEGER :: cum, cumm, i, i1, i2, i4, ichk, id, ihv, just, olen, tbflg
   INTEGER, EXTERNAL :: daymon
   REAL :: fract, inpmo, space, xinc, xp, xpos, ypos
   INTEGER, DIMENSION(12), SAVE :: llen, slen
   CHARACTER(1), DIMENSION(12), SAVE :: m
   CHARACTER(4), DIMENSION(12), SAVE :: mon
   CHARACTER(9), DIMENSION(12), SAVE :: month
   REAL, DIMENSION(2) :: x, y
   EXTERNAL angtx, angtxa, gpl, hvxlin, intchr, tmtics
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a time axis using months and years.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     NPTS   - number of months
   !     SIZEL  - height of lettering, in world coordinates
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot
   !     LY     - year
   !     LM     - month
   !     NDAYS  - total number of days for axis
   !     TSTYPE - time series type (2-point, 1-mean)
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA month/"JANUARY  ", "FEBRUARY ", "MARCH    ", "APRIL    ", "MAY      ", "JUNE     ", &
         &"JULY     ", "AUGUST   ", "SEPTEMBER", "OCTOBER  ", "NOVEMBER ", "DECEMBER "/
   DATA llen/7, 8, 5, 5, 3, 4, 4, 6, 9, 7, 8, 8/
   DATA mon/"JAN ", "FEB ", "MAR ", "APR ", "MAY ", "JUNE", "JULY", "AUG ", "SEPT", "OCT ", &
         & "NOV ", "DEC "/
   DATA slen/3, 3, 3, 3, 3, 4, 4, 3, 4, 3, 3, 3/
   DATA m/"J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i4 = 4

   !     set year labels every 1, 2, 5, 10, 20, ...years
   xinc = Xlen / (real(Npts) / 12.0)
   just = 0
   CALL intchr(Ly, i4, just, olen, c1)
   ichk = int(1.25 * anglen(i4, c1) / xinc) + 1
   IF (ichk == 4 .OR. ichk == 3) ichk = 5
   IF (ichk > 5) ichk = ((ichk - 1) / 10) * 10 + 10

   xinc = Xlen / real(Ndays)
   !     XINC = inches per day on plot
   cum = 0
   inpmo = xinc * 30.0

   !     draw lines at bottom and top
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   Lm = Lm - 1
   xp = 0.0
   cumm = 0
   DO i = 1, Npts
      Lm = Lm + 1
      IF (Lm > 12) THEN
         Ly = Ly + 1
         Lm = 1
      END IF
      id = daymon(Ly, Lm)

      IF (inpmo >= 10.0 * Sizel) THEN
         !         print month and spell out
         xpos = xp + 0.5 * real(id) * xinc
         IF (Tstype == 1) xpos = xpos - 0.5 * anglen(llen(Lm), month(Lm))
         ypos = -2.0 * Sizel
         ihv = 1
         CALL angtx(xpos, ypos, month(Lm), ihv)
      ELSE IF (inpmo >= 5.0 * Sizel) THEN
         !         print month, space for 4 letters
         xpos = xp + 0.5 * real(id) * xinc
         IF (Tstype == 1) xpos = xpos - 0.5 * anglen(slen(Lm), mon(Lm))
         ypos = -2.0 * Sizel
         ihv = 1
         CALL angtx(xpos, ypos, mon(Lm), ihv)
      ELSE IF (inpmo >= Sizel) THEN
         !         for real small plots just label with first letter of the month.
         !         print first letter of the month
         xpos = xp + 0.5 * real(id) * xinc
         IF (Tstype == 1) xpos = xpos - 0.5 * anglen(i1, m(Lm))
         ypos = -2.0 * Sizel
         ihv = 1
         CALL angtx(xpos, ypos, m(Lm), ihv)
         !       ELSE
         !         months won't be shown since not enough space
      END IF

      cum = cum + daymon(Ly, Lm)
      xp = real(cum) * xinc
      IF (inpmo >= Sizel .AND. Lm == 12) THEN
         fract = 0.75
      ELSE
         fract = 0.5
      END IF
      IF (inpmo >= Sizel .OR. Lm == 12) CALL tmtics(xp, Ylen, Sizel, fract, Alen)

      cumm = cumm + id
      IF (Lm == 12 .OR. i == Npts) THEN
         !         label the year
         IF (inpmo >= Sizel) THEN
            !           add year when months were shown
            space = real(cumm) * xinc
            IF (space > 6.0 * Sizel) THEN
               !             enough space for printing the year
               xpos = xp - 0.5 * space - 1.8 * Sizel
               ypos = -4.0 * Sizel
               just = 0
               CALL intchr(Ly, i4, just, olen, c1)
               IF (Ly < 2100) THEN
                  !               not "generic" year so plot
                  ihv = 1
                  CALL angtxa(xpos, ypos, olen, c1, ihv)
               END IF
            END IF
            IF (i < Npts) THEN
               !             put year mark if not beginning or end
               x(1) = xp
               IF (Tstype == 1) THEN
                  y(1) = -1.0 * Sizel
               ELSE
                  y(1) = -2.5 * Sizel
               END IF
               x(2) = xp
               y(2) = -4.0 * Sizel
               CALL gpl(i2, x, y)
            END IF
            cumm = 0
         ELSE
            !           no months, just label years
            space = real(cumm) * xinc
            IF (mod(Ly, ichk) == 0) THEN
               !             print year
               IF (ichk < 5) THEN
                  fract = 0.5
               ELSE
                  fract = 0.75
               END IF
               CALL tmtics(xp, Ylen, Sizel, fract, Alen)

               CALL intchr(Ly, i4, just, olen, c1)
               IF (Tstype == 1) THEN
                  !               center in space
                  xpos = xp - 0.5 * space - 0.5 * anglen(i4, c1)
               ELSE
                  !               center on point
                  xpos = xp - 0.5 * anglen(i4, c1)
               END IF
               ypos = -2.0 * Sizel
               ihv = 1
               !               check on first year
               IF (xpos > 0.0) CALL angtxa(xpos, ypos, olen, c1, ihv)
            ELSE
               fract = 0.5
               CALL tmtics(xp, Ylen, Sizel, fract, Alen)
            END IF
            cumm = 0
         END IF
      END IF
   END DO

   Botom = -4.0 * Sizel

END SUBROUTINE moaxis


SUBROUTINE yraxis(Xlen, Ylen, Npts, Sizel, Yr, Alen, Tstype, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   INTEGER, INTENT(IN) :: Npts
   REAL :: Sizel
   INTEGER :: Yr
   REAL :: Alen
   INTEGER, INTENT(IN) :: Tstype
   REAL, INTENT(OUT) :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1), DIMENSION(4) :: c1
   REAL :: fract, xinc, xp, yp
   INTEGER :: i, ichk, ihv, iyr, just, l4, len, olen, tbflg
   EXTERNAL angtxa, hvxlin, intchr, tmtics
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws time axis for annual data using years.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between,
   !              in world coordinates
   !     NPTS   - number of points
   !     SIZEL  - height of lettering, in world coordinates
   !     YR     - starting year
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot
   !     TSTYPE - type of time series (2-point, 1-mean)
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   xinc = Xlen / real(Npts)
   !     set year labels every 1, 2, 5, 10, 20, ...years
   just = 0
   len = 4
   CALL intchr(Yr, len, just, olen, c1)
   ichk = int(1.25 * anglen(l4, c1) / xinc) + 1
   IF (ichk == 4 .OR. ichk == 3) ichk = 5
   IF (ichk > 5) ichk = ((ichk - 1) / 10) * 10 + 10

   !     draw axes lines at bottom and top
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   !     year
   iyr = Yr - 1

   DO i = 1, Npts
      iyr = iyr + 1
      xp = real(i) * xinc
      yp = 0.0
      IF (mod(iyr, ichk) == 0) THEN
         !         print year
         IF (ichk < 5) THEN
            fract = 0.5
         ELSE
            fract = 0.75
         END IF
         CALL tmtics(xp, Ylen, Sizel, fract, Alen)

         CALL intchr(iyr, len, just, olen, c1)
         IF (Tstype == 1) THEN
            !           center in space
            xp = xp - 0.5 * xinc - 0.5 * anglen(l4, c1)
         ELSE
            !           center on point
            xp = xp - 0.5 * anglen(l4, c1)
         END IF
         yp = -2.0 * Sizel
         ihv = 1
         CALL angtxa(xp, yp, olen, c1, ihv)
      ELSE
         fract = 0.5
         CALL tmtics(xp, Ylen, Sizel, fract, Alen)
      END IF
   END DO

   Botom = -2.0 * Sizel

END SUBROUTINE yraxis


SUBROUTINE tmtics(Xp, Ylen, Sizel, Fract, Alen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xp
   REAL, INTENT(IN) :: Ylen
   REAL, INTENT(IN) :: Sizel
   REAL, INTENT(IN) :: Fract
   REAL, INTENT(IN) :: Alen
   !
   ! Local variable declarations
   !
   REAL :: base, tsiz
   INTEGER :: i2
   REAL, DIMENSION(2) :: xpt, ypt
   EXTERNAL gpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine places tic marks for time on botton and top
   !     of main plot and on auxilary plot if used.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XP     - horizontal location on plot, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between,
   !              in world coordinates
   !     SIZEL  - height of lettering, in world coordinates
   !     FRACT  - tic size, as a fraction of SIZEL
   !     ALEN   - auxilary plot axis length
   !              0 - no auxilary plot
   !              1 - auxilary plot

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   tsiz = Sizel * Fract
   xpt(1) = Xp
   ypt(1) = 0.0
   xpt(2) = Xp
   ypt(2) = tsiz
   CALL gpl(i2, xpt, ypt)
   !     top line main plot
   ypt(1) = Ylen - tsiz
   ypt(2) = Ylen
   CALL gpl(i2, xpt, ypt)
   !     tics for auxiliary plot
   IF (Alen > 0.0001) THEN
      base = Ylen + 1.5 * Sizel
      !       bottom of aux plot
      ypt(1) = base
      ypt(2) = base + 0.6 * tsiz
      CALL gpl(i2, xpt, ypt)
      !       top of aux plot
      ypt(1) = base + Alen - 0.6 * tsiz
      ypt(2) = base + Alen
      CALL gpl(i2, xpt, ypt)
   END IF

END SUBROUTINE tmtics


SUBROUTINE lgaxis(Xlen, Ylen, Lbaxis, Sizel, Miny, Maxy, Lftrt, Aux)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   CHARACTER(1), DIMENSION(80) :: Lbaxis
   REAL :: Sizel
   INTEGER, INTENT(IN) :: Miny
   INTEGER, INTENT(IN) :: Maxy
   INTEGER :: Lftrt
   REAL :: Aux
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   INTEGER :: decpla, enote, i, i2, idum, iflg, ihv, j, just, len, olen, sigdig
   INTEGER, EXTERNAL :: lenstr
   REAL :: m1, p1, xp, xpmin, xs, ydelt, yp, ypp, yvalue, zero
   CHARACTER(1), DIMENSION(14) :: str
   REAL, DIMENSION(2) :: xpt, ypt
   EXTERNAL adcoma, angtxa, clnsft, decchx, gpl, gschh, gschup, hvylin, intchr, labyax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a logrithmic Y-axis on the left or
   !     right side of the plot.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or length of main Y-axis and
   !              auxilary axis plus small space between,
   !              in world coordinates
   !     LBAXIS - character string for axis label.
   !     SIZEL  - height of lettering, in world coordinates
   !     MINY   - log base 10 for minimum value for axis
   !     MAXY   - log base 10 for maximum value for axis
   !     LFTRT  - axis indicator
   !              1 - left axis
   !              2 - right axis
   !     AUX    - location of label if < 0.0 for alignment with auxilary
   !              plot

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTION + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   m1 = -1.0
   p1 = 1.0
   zero = 0.0
   i2 = 2
   decpla = 5
   sigdig = 4
   len = 14
   just = 1

   !     draw axis line
   CALL hvylin(Xlen, Ylen, Lftrt)

   !     draw axis tics
   IF (Lftrt == 2) THEN
      xp = Xlen
      xs = -Sizel
   ELSE
      xs = Sizel
      xp = 0.0
   END IF
   yp = 0.0
   ydelt = Ylen / real(Maxy - Miny)
   DO i = (Miny + 1), Maxy
      !       put tics along y-axis
      IF (0.12 * ydelt > Sizel) THEN
         !         put additional tics
         DO j = 2, 9
            ypp = yp + alog10(real(j)) * ydelt
            xpt(1) = xp
            ypt(1) = ypp
            xpt(2) = xp + 0.3 * xs
            ypt(2) = ypp
            CALL gpl(i2, xpt, ypt)
         END DO
      END IF
      yp = yp + ydelt
      xpt(1) = xp
      ypt(1) = yp
      xpt(2) = xp + 0.5 * xs
      ypt(2) = yp
      CALL gpl(i2, xpt, ypt)
   END DO

   !     label log Y-axis
   yp = 0.0
   xpmin = -Sizel
   iflg = 1

   enote = 0
   IF (Miny < 3 .OR. Maxy > 5) enote = 1
   DO i = Miny, Maxy
      IF (enote == 0) THEN
         !         reasonable size numbers
         yvalue = 10.0**i
         CALL decchx(yvalue, len, sigdig, decpla, str)
         CALL clnsft(len, iflg, str, olen, idum)
         IF (yvalue >= 1000.0) THEN
            CALL adcoma(len, str)
            olen = lenstr(len, str)
         END IF
         olen = lenstr(len, str)
         xp = -anglen(olen, str) - 0.8 * Sizel
         IF (xp < xpmin) xpmin = xp
         IF (Lftrt == 2) xp = Xlen + 0.8 * Sizel
         ypp = yp - 0.5 * Sizel
         ihv = 1
         CALL angtxa(xp, ypp, olen, str, ihv)
      ELSE
         !         big numbers
         str(1) = "1"
         str(2) = "0"
         len = 3
         CALL intchr(i, len, just, olen, str(3))
         IF (i == 0 .OR. i == 1) olen = 0
         len = 2
         IF (i == 0) len = 1
         xp = -anglen(len, str) - 0.8 * Sizel
         !           add space for exponent
         IF (olen > 0) xp = xp - 0.7 * anglen(olen, str(3))
         IF (xp < xpmin) xpmin = xp
         IF (Lftrt == 2) xp = Xlen + 0.8 * Sizel
         ypp = yp - 0.5 * Sizel
         ihv = 1
         CALL angtxa(xp, ypp, len, str, ihv)
         IF (olen > 0) THEN
            !           write exponent
            xp = xp + anglen(len, str(1))
            ypp = ypp + 0.65 * Sizel
            CALL gschh(0.7 * Sizel)
            CALL angtxa(xp, ypp, olen, str(3), ihv)
            CALL gschh(Sizel)
         END IF
      END IF
      yp = yp + ydelt
   END DO

   !     set to write up side
   CALL gschup(m1, zero)
   !     title axis
   CALL labyax(Lbaxis, Sizel, Aux, xpmin, Lftrt, Xlen, Ylen)
   !     back to horiz write
   CALL gschup(zero, p1)

END SUBROUTINE lgaxis


SUBROUTINE araxis(Xlen, Ylen, Lbaxis, Sizel, Ymin, Ymax, Lftrt, Aux, Tics)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   CHARACTER(1), DIMENSION(80) :: Lbaxis
   REAL :: Sizel
   REAL, INTENT(INOUT) :: Ymin
   REAL, INTENT(IN) :: Ymax
   INTEGER :: Lftrt
   REAL :: Aux
   INTEGER, INTENT(IN) :: Tics
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1) :: blnk
   INTEGER :: decpla, i, i2, idum, iflg, ihv, len, mxdp, olen, sigdig, tm1, tp1
   INTEGER, EXTERNAL :: lenstr
   REAL :: m1, p1, xp, xpmin, xs, ydelt, yinc, yp, ypp, yvalue, zero
   CHARACTER(1), DIMENSION(14) :: str
   REAL, DIMENSION(2) :: xpt, ypt
   EXTERNAL adcoma, angtxa, clnsft, decchx, gpl, gschup, hvylin, labyax, zipc
   !
   ! End of declarations
   !

   !      + + + PURPOSE + + +
   !     This routine draws an arithmetic Y-axis on the left or
   !     right hand side.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between,
   !              in world coordinates
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering, in world coordinates
   !     YMIN   - array of minimum values
   !     YMAX   - array of maximum values
   !     LFTRT  - axis indicator
   !              1 - left axis
   !              2 - right axis
   !     AUX    - location of label if < 0.0 for alignment with auxilary
   !              plot
   !     TICS   - number of tics on the axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTION + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i2 = 2
   m1 = -1.0
   p1 = 1.0
   zero = 0.0
   blnk = " "
   decpla = 5
   sigdig = 4
   len = 14

   !     draw axis line(s)
   CALL hvylin(Xlen, Ylen, Lftrt)

   !     adjustment for prime bug
   IF (abs(Ymin) < 1.0E-8) Ymin = 0.0

   !     draw axis tics
   IF (Lftrt == 2) THEN
      xp = Xlen
      xs = -Sizel
   ELSE
      xs = Sizel
      xp = 0.0
   END IF
   yp = 0.0
   !     number of tics on Y-axis
   tp1 = Tics + 1
   tm1 = Tics - 1
   ydelt = Ylen / real(Tics)
   DO i = 1, tm1
      yp = yp + ydelt
      xpt(1) = xp
      ypt(1) = yp
      xpt(2) = xp + 0.5 * xs
      ypt(2) = yp
      CALL gpl(i2, xpt, ypt)
   END DO

   !     label  Y-axis
   yp = 0.0
   yvalue = Ymin
   yinc = (Ymax - Ymin) / real(Tics)
   !     determine decimal places
   mxdp = 0
   iflg = 1
   DO i = 1, tp1
      CALL decchx(yvalue, len, sigdig, decpla, str)
      CALL clnsft(len, iflg, str, olen, idum)
      IF (idum > mxdp) mxdp = idum
      yvalue = yvalue + yinc
   END DO

   decpla = mxdp
   yvalue = Ymin
   IF (decpla > 0) iflg = 0
   xpmin = -Sizel
   CALL zipc(len, blnk, str)
   DO i = 1, tp1
      IF (i == 1 .AND. abs(yvalue) < 1.0E-6) THEN
         olen = 1
         str(1) = "0"
      ELSE
         CALL decchx(yvalue, len, sigdig, decpla, str)
         CALL clnsft(len, iflg, str, olen, idum)
         IF (yvalue >= 1000.0) THEN
            CALL adcoma(len, str)
            olen = lenstr(len, str)
         END IF
      END IF
      xp = -anglen(olen, str) - 0.8 * Sizel
      IF (xp < xpmin) xpmin = xp
      IF (Lftrt == 2) xp = Xlen + 0.8 * Sizel
      ypp = yp - 0.5 * Sizel
      ihv = 1
      CALL angtxa(xp, ypp, olen, str, ihv)
      yp = yp + ydelt
      yvalue = yvalue + yinc
   END DO

   !     write up the side
   CALL gschup(m1, zero)
   !     title axis
   CALL labyax(Lbaxis, Sizel, Aux, xpmin, Lftrt, Xlen, Ylen)
   !     back to horiz write
   CALL gschup(zero, p1)

END SUBROUTINE araxis


SUBROUTINE lxaxis(Xlen, Ylen, Lbaxis, Sizel, Minx, Maxx, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   CHARACTER(1), DIMENSION(80) :: Lbaxis
   REAL :: Sizel
   INTEGER, INTENT(IN) :: Minx
   INTEGER, INTENT(IN) :: Maxx
   REAL :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   INTEGER :: decpla, enote, i, i2, idum, iflg, ihv, j, just, k, len, olen, sigdig, sign, tbflg
   INTEGER, EXTERNAL :: lenstr
   REAL :: one, tlen, xdelt, xp, xpp, xvalue, yp, ypp, zero
   CHARACTER(1), DIMENSION(14) :: str
   REAL, DIMENSION(3) :: xpt, ypt
   EXTERNAL adcoma, angtxa, clnsft, decchx, gpl, gschh, gschup, hvxlin, intchr, labxax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a logrithmetic X-axis on top and bottom

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between,
   !              in world coordinates
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering, in world coordinates
   !     MINX   - minimum value for X-axis
   !     MAXX   - maximum value for X-axis
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTION + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i2 = 2
   zero = 0.0
   one = 1.0
   decpla = 5
   sigdig = 4
   len = 14
   just = 1

   !     set character up vector
   CALL gschup(zero, one)

   xdelt = Xlen / real(Maxx - Minx)

   !     draw axis lines
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   DO k = 1, 2
      xp = 0.0
      IF (k == 1) THEN
         !         draw axis tics on bottom
         yp = 0.0
         sign = 1
      ELSE
         !         draw axis tics on top
         yp = Ylen
         sign = -1
      END IF
      DO i = (Minx + 1), Maxx
         IF (0.12 * xdelt > Sizel) THEN
            !           additional tics
            DO j = 2, 9
               xpp = xp + alog10(real(j)) * xdelt
               xpt(1) = xpp
               ypt(1) = yp
               xpt(2) = xpp
               ypt(2) = yp + 0.3 * (sign * Sizel)
               CALL gpl(i2, xpt, ypt)
            END DO
         END IF
         xp = xp + xdelt
         xpt(1) = xp
         ypt(1) = yp
         xpt(2) = xp
         ypt(2) = yp + 0.5 * (sign * Sizel)
         CALL gpl(i2, xpt, ypt)
      END DO
   END DO

   !     label log X-axis on bottom.
   yp = -2.0 * Sizel
   iflg = 1
   enote = 0
   IF (Minx < 3 .OR. Maxx > 5) enote = 1
   DO i = Minx, Maxx
      IF (enote == 0) THEN
         xvalue = 10.0**i
         !         reasonable size numbers
         CALL decchx(xvalue, len, sigdig, decpla, str)
         CALL clnsft(len, iflg, str, olen, idum)
         IF (xvalue >= 1000.0) THEN
            CALL adcoma(len, str)
            olen = lenstr(len, str)
         END IF
         xp = real(i - Minx) * xdelt - 0.5 * anglen(olen, str)
         ihv = 1
         CALL angtxa(xp, yp, olen, str, ihv)
      ELSE
         !         big numbers
         str(1) = "1"
         str(2) = "0"
         len = 3
         CALL intchr(i, len, just, olen, str(3))
         IF (i == 0 .OR. i == 1) olen = 0
         len = 2
         IF (i == 0) len = 1
         IF (olen > 0) THEN
            tlen = anglen(olen, str(3))
         ELSE
            tlen = 0.0
         END IF
         xp = real(i - Minx) * xdelt - 0.5 * anglen(len, str) - 0.35 * tlen
         ihv = 1
         CALL angtxa(xp, yp, len, str, ihv)
         IF (olen > 0) THEN
            !           write exponent
            xp = xp + anglen(len, str)
            ypp = yp + 0.65 * Sizel
            CALL gschh(0.7 * Sizel)
            CALL angtxa(xp, ypp, olen, str(3), ihv)
            CALL gschh(Sizel)
         END IF
      END IF
   END DO

   !     title axis on bottom.
   CALL labxax(Lbaxis, Sizel, Xlen, Botom)

END SUBROUTINE lxaxis


SUBROUTINE axaxis(Xlen, Ylen, Lbaxis, Sizel, Xmin, Xmax, Tics, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   CHARACTER(1), DIMENSION(80) :: Lbaxis
   REAL :: Sizel
   REAL, INTENT(INOUT) :: Xmin
   REAL, INTENT(IN) :: Xmax
   INTEGER, INTENT(IN) :: Tics
   REAL :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen
   CHARACTER(1) :: blnk
   INTEGER :: decpla, i, i2, idum, iflg, ihv, ispace, k, len, mxdp, olen, sigdig, sign, tbflg, &
         & tm1, tp1
   INTEGER, EXTERNAL :: lenstr
   REAL :: one, space, xdelt, xinc, xlge, xp, xvalue, yp, zero
   CHARACTER(1), DIMENSION(14) :: str
   REAL, DIMENSION(2) :: xpt, ypt
   EXTERNAL adcoma, angtxa, clnsft, decchx, gpl, gschup, hvxlin, labxax, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws an arithmetic X-axis.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering, in world coordinates
   !     XMIN   - minimum value for X-axis
   !     XMAX   - maximum value for X-axis
   !     TICS   - number of tics on the axis
   !     BOTOM  - location of botom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTION + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   zero = 0.0
   one = 1.0
   i2 = 2
   blnk = " "
   decpla = 5
   sigdig = 4
   len = 14

   !     set character up vector
   CALL gschup(zero, one)
   !     adjustment for prime bug
   IF (abs(Xmin) < 1.0E-8) Xmin = 0.0

   !     draw axis lines
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)

   tp1 = Tics + 1
   tm1 = Tics - 1
   xdelt = Xlen / real(Tics)
   DO k = 1, 2
      xp = 0.0
      IF (k == 1) THEN
         !         draw axis tics on bottom
         yp = 0.0
         sign = 1
      ELSE
         !         draw axis tics on top
         yp = Ylen
         sign = -1
      END IF
      !       number of tics on X-axis
      DO i = 1, tm1
         xp = xp + xdelt
         xpt(1) = xp
         ypt(1) = yp
         xpt(2) = xp
         ypt(2) = yp + 0.5 * (sign * Sizel)
         CALL gpl(i2, xpt, ypt)
      END DO
   END DO

   !     label X-axis on bottom
   yp = -2.0 * Sizel
   xp = 0.0
   xvalue = Xmin
   xinc = (Xmax - Xmin) / real(Tics)
   !     determine decimal places
   mxdp = 0
   iflg = 1
   DO i = 1, tp1
      CALL decchx(xvalue, len, sigdig, decpla, str)
      CALL clnsft(len, iflg, str, olen, idum)
      IF (idum > mxdp) mxdp = idum
      xvalue = xvalue + xinc
   END DO
   decpla = mxdp
   xvalue = Xmin
   IF (decpla > 0) iflg = 0

   !     determine spacing
   xlge = Xmax
   IF (Xmin > xlge) xlge = Xmin
   CALL decchx(xlge, len, sigdig, decpla, str)
   CALL clnsft(len, iflg, str, olen, idum)
   IF (xlge >= 1000.0) THEN
      CALL adcoma(len, str)
      olen = lenstr(len, str)
   END IF
   !     get length
   space = anglen(olen, str)
   ispace = int((space + Sizel) / xdelt) + 1

   DO i = 1, tp1
      IF (mod(i + 1, ispace) == 0) THEN
         CALL zipc(len, blnk, str)
         IF (i == 1 .AND. abs(xvalue) < 1.0E-6) THEN
            str(1) = "0"
            olen = 1
         ELSE
            CALL decchx(xvalue, len, sigdig, decpla, str)
            CALL clnsft(len, iflg, str, olen, idum)
            IF (xvalue >= 1000.0) THEN
               CALL adcoma(len, str)
               olen = lenstr(len, str)
            END IF
         END IF
         xp = real(i - 1) * xdelt - 0.5 * anglen(olen, str)
         ihv = 1
         CALL angtxa(xp, yp, olen, str, ihv)
      END IF
      xvalue = xvalue + xinc
   END DO

   !     title axis on bottom.
   CALL labxax(Lbaxis, Sizel, Xlen, Botom)

END SUBROUTINE axaxis


SUBROUTINE rhtbdr(Transf, Tics, Xlen, Ylen, Sizel, Minx, Maxx)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Transf
   INTEGER, INTENT(IN) :: Tics
   REAL :: Xlen
   REAL :: Ylen
   REAL, INTENT(IN) :: Sizel
   INTEGER, INTENT(IN) :: Minx
   INTEGER, INTENT(IN) :: Maxx
   !
   ! Local variable declarations
   !
   INTEGER :: i, i2, j, lrflg, tm1
   REAL :: xp, ydelt, yp, ypp
   REAL, DIMENSION(3) :: xpt, ypt
   EXTERNAL gpl, hvylin
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a right border if a right axis is not needed.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TRANSF - type of axis
   !              1 - arithmetic
   !              2 - logrithmic
   !     TICS   - number of tics for axis
   !     XLEN   - length of X-axis, in world coordinates
   !     YLEN   - length of y-axis or lenght of main Y-axis and
   !              auxilary axis plus small space between, in world
   !              coordinates
   !     SIZEL  - height of lettering, in world coordinates
   !     MINX   - minimum value for X-axis
   !     MAXX   - maximum value for X-axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   !     draw right line of axis
   lrflg = 2
   CALL hvylin(Xlen, Ylen, lrflg)

   IF (Transf == 2) THEN
      !       logarithmic tics drawn on right
      ydelt = Ylen / real(Maxx - Minx)
      xp = Xlen
      yp = 0.0
      DO i = (Minx + 1), Maxx
         IF (0.12 * ydelt > Sizel) THEN
            !           put additional tics
            DO j = 2, 9
               ypp = yp + alog10(real(j)) * ydelt
               xpt(1) = xp
               ypt(1) = ypp
               xpt(2) = xp - 0.3 * Sizel
               ypt(2) = ypp
               CALL gpl(i2, xpt, ypt)
            END DO
         END IF
         yp = yp + ydelt
         xpt(1) = xp
         ypt(1) = yp
         xpt(2) = xp - 0.5 * Sizel
         ypt(2) = yp
         CALL gpl(i2, xpt, ypt)
      END DO
   ELSE IF (Tics > 0) THEN
      !       draw tics on the right for arithmetic scale
      tm1 = Tics - 1
      ydelt = Ylen / real(Tics)
      xp = Xlen
      yp = 0.0
      DO i = 1, tm1
         yp = yp + ydelt
         xpt(1) = xp
         ypt(1) = yp
         xpt(2) = xp - 0.5 * Sizel
         ypt(2) = yp
         CALL gpl(i2, xpt, ypt)
      END DO
   END IF

END SUBROUTINE rhtbdr


SUBROUTINE pbaxis(Xlen, Ylen, Lbaxis, Sizel, Stdev, Porr, Botom)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL :: Xlen
   REAL :: Ylen
   CHARACTER(1), DIMENSION(80) :: Lbaxis
   REAL :: Sizel
   REAL, INTENT(IN) :: Stdev
   INTEGER, INTENT(IN) :: Porr
   REAL :: Botom
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: anglen, gausex
   INTEGER :: decpla, i, i2, idum, iflg, ihv, imax, imin, j, len, olen, sigdig, tbflg
   REAL :: dscal, x, xlp, xneed, xused, ylp
   REAL, DIMENSION(19), SAVE :: pct, rtp
   CHARACTER(1), DIMENSION(5) :: str
   REAL, DIMENSION(19) :: xp
   REAL, DIMENSION(2) :: xpt
   REAL, DIMENSION(4) :: yp
   EXTERNAL angtxa, clnsft, decchx, gpl, hvxlin, labxax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine draws a normal probability axis.

   !     + + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN   - length of x axis in world coordinates
   !     YLEN   - length of y axis in world coordinates
   !     LBAXIS - character string for axis label
   !     SIZEL  - height of lettering in world coordinates.
   !     STDEV  - number of standard deviations to use for bounds on axis
   !     PORR   - flag for type of labeling
   !              1- percent probability  (exceedence)
   !              2- recurrence interval  (exceedence)
   !              3- probability as a fraction  (exceedence)
   !              4- percent probability  (non-exceedence)
   !              5- recurrence interval  (non-exceedence)
   !              6- probability as a fraction  (non-exceedence)
   !     BOTOM  - location of bottom line of label in world
   !              coordinates below axis

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA pct/99.9, 99.8, 99.5, 99.0, 98.0, 95.0, 90.0, 80.0, 70.0, 50.0, 30.0, 20.0, 10.0, 5.0, 2.0,&
         1.0, 0.5, &
         & 0.2, 0.1/
   DATA rtp/1.001, 1.002, 1.005, 1.01, 1.02, 1.05, 1.1, 1.25, 1.5, 2.0, 3.0, 5.0, 10.0, 20.0, &
         & 50.0, 100.0, 200.0, 500.0, 1000.0/

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   !     draw bottom and top lines
   tbflg = 3
   CALL hvxlin(Xlen, Ylen, tbflg)
   !     YP(1..2) for bottom tic
   !     YP(3..4) for top tic
   yp(1) = 0.0
   yp(2) = Sizel * 0.5
   yp(3) = Ylen
   yp(4) = Ylen - 0.5 * Sizel
   dscal = Xlen / (2.0 * Stdev)

   !     draw tics
   imin = 20
   DO i = 1, 19
      IF (Porr <= 3) THEN
         !         scale 99 - 1
         j = i
      ELSE
         !       scale 1 - 99
         j = 20 - i
      END IF
      IF (Porr == 2 .OR. Porr == 5) THEN
         x = 1.0 / rtp(j)
      ELSE
         x = pct(j) / 100.0
      END IF
      xp(j) = dscal * (gausex(x) + Stdev)
      IF (xp(j) > 0.0 .AND. xp(j) < Xlen) THEN
         IF (i < imin) imin = i
         xpt(1) = xp(j)
         xpt(2) = xp(j)
         CALL gpl(i2, xpt, yp(1))
         CALL gpl(i2, xpt, yp(3))
      END IF
   END DO
   imax = 19 + 1 - imin

   !     label axis
   iflg = 1
   len = 5
   ylp = -1.5 * Sizel
   xused = -0.5 * Sizel
   DO i = imin, imax
      IF (Porr <= 3) THEN
         !         scale 99 - 1
         j = i
      ELSE
         !         scale 1 - 99
         j = 20 - i
      END IF
      IF (Porr == 2 .OR. Porr == 5) THEN
         !         recurrence interval
         x = rtp(j)
         IF (x > 1.9) THEN
            sigdig = 2
            decpla = 0
         ELSE IF (x > 1.009) THEN
            sigdig = 3
            decpla = 2
         ELSE
            sigdig = 4
            decpla = 3
         END IF
      ELSE IF (Porr == 3 .OR. Porr == 6) THEN
         !         probability as a fraction
         x = 0.01 * pct(j)
         IF (x > 0.991) THEN
            sigdig = 3
            decpla = 3
         ELSE IF (x > 0.009) THEN
            sigdig = 2
            decpla = 2
         ELSE
            sigdig = 2
            decpla = 3
         END IF
      ELSE
         !         probability as percent
         x = pct(j)
         IF (x > 99.1) THEN
            sigdig = 3
            decpla = 1
         ELSE IF (x > 0.99) THEN
            sigdig = 2
            decpla = 0
         ELSE
            sigdig = 3
            decpla = 1
         END IF
      END IF
      CALL decchx(x, len, sigdig, decpla, str)
      CALL clnsft(len, iflg, str, olen, idum)
      xneed = anglen(olen, str)
      xlp = xp(i) - 0.5 * xneed
      ihv = 1
      IF (xlp > (xused + 0.5 * Sizel)) THEN
         !         enough space so label the tic
         CALL angtxa(xlp, ylp, olen, str, ihv)
         xused = xp(i) + 0.5 * xneed
      END IF
   END DO

   !     title axis
   Botom = -4.0 * Sizel
   CALL labxax(Lbaxis, Sizel, Xlen, Botom)

END SUBROUTINE pbaxis


SUBROUTINE hvxlin(Xlen, Ylen, Tbflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ylen
   INTEGER, INTENT(IN) :: Tbflg
   !
   ! Local variable declarations
   !
   INTEGER :: i2
   REAL, DIMENSION(2) :: xp, yp
   EXTERNAL gpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine prints heavy lines for top and bottom x-axis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN  - length of x-axis
   !     YLEN  - length of y-axis
   !     TBFLG - top/bottom flag, 1- bottom line, 2- top line, 3- both lines
   !                              4- middle line

   !     + + + LOCAL VARIABLES + + +
   !     REAL      FAT,ONE

   !     + + + EXTERNALS + + +
   !     EXTERNAL   GSLWSC

   !     + + + DATA INITIALIZATIONS + + +
   !     DATA FAT,ONE/2.0,1.0/

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   !     Note: to set line width to 50% greater, CALL GSLWSC (FAT)

   !     set x coordinates
   xp(1) = 0.0
   xp(2) = Xlen
   IF (Tbflg == 1 .OR. Tbflg == 3) THEN
      !       draw bottom line
      yp(1) = 0.0
      yp(2) = 0.0
      CALL gpl(i2, xp, yp)
   END IF
   IF (Tbflg == 2 .OR. Tbflg == 3) THEN
      !       draw top line
      yp(1) = Ylen
      yp(2) = Ylen
      CALL gpl(i2, xp, yp)
   END IF
   IF (Tbflg == 4) THEN
      !       draw middle line
      yp(1) = Ylen / 2.0
      yp(2) = Ylen / 2.0
      CALL gpl(i2, xp, yp)
   END IF

   !     Note: to reset line width, CALL GSLWSC (ONE)

END SUBROUTINE hvxlin


SUBROUTINE hvylin(Xlen, Ylen, Lrflg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xlen
   REAL, INTENT(IN) :: Ylen
   INTEGER, INTENT(IN) :: Lrflg
   !
   ! Local variable declarations
   !
   INTEGER :: i2
   REAL, DIMENSION(2) :: xp, yp
   EXTERNAL gpl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     routine prints heavy lines for right and left y-axis

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XLEN  - length of x-axis
   !     YLEN  - length of y-axis
   !     LRFLG - left/right flag, 1- left line, 2- right line, 3- both lines

   !     + + + LOCAL VARIABLES + + +
   !     REAL      FAT,ONE

   !     + + + EXTERNALS + + +
   !     EXTERNAL   GSLWSC

   !     + + + DATA INITIALIZATIONS + + +
   !     DATA FAT,ONE/2.0,1.0/

   !     + + + END SPECIFICATIONS + + +

   i2 = 2

   !     Note: to set line width to 50% greater, CALL GSLWSC (FAT)

   !     set y coordinates
   yp(1) = 0.0
   yp(2) = Ylen
   IF (Lrflg == 1 .OR. Lrflg == 3) THEN
      !       draw left line
      xp(1) = 0.0
      xp(2) = 0.0
      CALL gpl(i2, xp, yp)
   END IF
   IF (Lrflg == 2 .OR. Lrflg == 3) THEN
      !       draw right line
      xp(1) = Xlen
      xp(2) = Xlen
      CALL gpl(i2, xp, yp)
   END IF

   !     Note, to reset line width, CALL GSLWSC (ONE)

END SUBROUTINE hvylin
