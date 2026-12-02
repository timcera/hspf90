!     utdate.f 2.1 9/4/91

SUBROUTINE ckdate(Date1, Date2, Flag)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the calendar order of two dates.  The dates are
   !     assumed to be valid.
   !     Examples:      DATE1               DATE2         FLAG
   !              1980/10/1 00:00:00  1980/10/1 24:00:00   -1
   !              1980/10/1 24:00:00  1980/10/1 00:00:00    1
   !              1980/10/1 24:00:00  1980/10/2 00:00:00   -1
   !              1980/10/2 00:00:00  1980/10/1 24:00:00    1
   !              1980/10/1 24:00:00  1980/10/1 24:00:00    0

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   INTEGER, INTENT(OUT) :: Flag

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first date
   !     DATE2  - second date
   !     FLAG   - flag indicating order of dates
   !               1 - DATE1 follows DATE2
   !               0 - DATE1 is the same date as DATE2
   !              -1 - DATE2 follows DATE1

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Flag = -99
   i = 0
   Loop_1_1: DO

      i = i + 1

      IF (Date1(i) < Date2(i)) THEN
         !         first date is before second date
         Flag = -1
         !         first date follows or equals second date
      ELSE IF (Date1(i) > Date2(i)) THEN
         !           first date follows second date
         Flag = 1
      ELSE IF (i == 6) THEN
         !           all parts of dates are equal
         Flag = 0
      END IF

      IF (i >= 6 .OR. Flag/=-99) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE ckdate


SUBROUTINE cmptim(Tcode1, Tstep1, Tcode2, Tstep2, Tstepf, Tcdcmp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Compare one time unit and step to a second time unit and
   !     step.  Two flags are returned.  The first flag indicates
   !     compatible/incompatible time steps.  The second flag
   !     indicates which time step is smaller.  Time steps are
   !     considered compatible if one is an even multiple of the
   !     other.  One hour and 30 minutes are compatible; one hour
   !     and 90 minutes are incompatible.  Comparison of time units
   !     and time steps which cross the day-month boundry are handled
   !     a little different.  If the smaller time step is a day or
   !     less and is compatible with 1 day and the larger time step
   !     is compatible with one month, than the smaller and the
   !     larger time steps are considered to be compatible.  The time
   !     step of a day or less will be considered to be the smaller
   !     time step.
   !     EXAMPLES:  TCODE1 TSTEP1 TCODE2 TSTEP2 TSTEPF TCDCMP
   !                  3      1      2      60     0      0
   !                  3      1      2      90     1      1
   !                  3      1      2      30     0      2

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tcode1
   INTEGER, INTENT(IN) :: Tstep1
   INTEGER, INTENT(IN) :: Tcode2
   INTEGER, INTENT(IN) :: Tstep2
   INTEGER, INTENT(OUT) :: Tstepf
   INTEGER, INTENT(OUT) :: Tcdcmp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TCODE1 - time units code
   !              1 - second    4 - day
   !              2 - minute    5 - month
   !              3 - hour      6 - year
   !     TSTEP1 - time step, in TCODE1 units
   !     TCODE2 - time units code
   !              1 - second    4 - day
   !              2 - minute    5 - month
   !              3 - hour      6 - year
   !     TSTEP2 - time step in TCODE2 units
   !     TSTEPF - time step compatability flag
   !              0 - compatible time steps
   !              1 - incompatible time steps
   !     TCDCMP - flag indicating order of time steps
   !               0 - time steps are the same
   !               1 - first time step is smaller
   !               2 - second time step is smaller
   !              -1 - time units span day-month boundry

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(2) :: tc, tcdx, ts, tsfx
   INTEGER :: tcx, tsx

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL cmptm2

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tc(1) = Tcode1
   tc(2) = Tcode2
   ts(1) = Tstep1
   ts(2) = Tstep2

   IF (tc(1) < 1 .OR. tc(1) > 6 .OR. tc(2) < 1 .OR. tc(2) > 6 .OR. ts(1) < 1 .OR. ts(1) > 1440 .OR.&
         & ts(2) < 1 .OR. ts(2) > 1440) THEN
      !       an invalid time units code or time step
      Tstepf = 1
      Tcdcmp = -1
   ELSE IF ((tc(1) <= 4 .AND. tc(2) >= 5) .OR. (tc(2) <= 4 .AND. tc(1) >= 5)) THEN
      !       special case for time units that cross day-month boundry
      Tstepf = 1
      Tcdcmp = -1
      IF (tc(1) <= 4) THEN
         !         first time unit is day or smaller, second is month or larger
         tsx = 1
         tcx = 4
         CALL cmptm2(tc(1), ts(1), tcx, tsx, tsfx(1), tcdx(1))
         tsx = 1
         tcx = 5
         CALL cmptm2(tc(2), ts(2), tcx, tsx, tsfx(2), tcdx(2))
         IF (tsfx(1) == 0 .AND. tsfx(2) == 0) THEN
            !           times compatible with boundaries
            IF ((tcdx(1) == 0 .OR. tcdx(1) == 1) .AND. (tcdx(2) == 0 .OR. tcdx(2) == 2)) THEN
               !             smaller time a day or less, larger time a month or more
               Tstepf = 0
               Tcdcmp = 1
            END IF
         END IF
      ELSE
         !         second time unit is day or smaller, first is month or larger
         tsx = 1
         tcx = 5
         CALL cmptm2(tc(1), ts(1), tcx, tsx, tsfx(1), tcdx(1))
         tsx = 1
         tcx = 4
         CALL cmptm2(tc(2), ts(2), tcx, tsx, tsfx(2), tcdx(2))
         IF (tsfx(1) == 0 .AND. tsfx(2) == 0) THEN
            !           times compatible with boundaries
            IF ((tcdx(1) == 0 .OR. tcdx(1) == 2) .AND. (tcdx(2) == 0 .OR. tcdx(2) == 1)) THEN
               !             larger time a month or more, smaller time a day or less
               Tstepf = 0
               Tcdcmp = 2
            END IF
         END IF
      END IF
   ELSE
      !       valid time steps and units do not cross day-month boundry
      CALL cmptm2(tc(1), ts(1), tc(2), ts(2), Tstepf, Tcdcmp)
   END IF

END SUBROUTINE cmptim


SUBROUTINE cmptm2(Tc1, Ts1, Tc2, Ts2, Tstepf, Tcdcmp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine compares one time unit and step to a second time
   !     unit and step.  Two flags are returned.  The first flag
   !     indicates compatible/incompatible time steps.  The second flag
   !     indicates which timestep is smaller.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Tc1
   INTEGER, INTENT(INOUT) :: Ts1
   INTEGER, INTENT(INOUT) :: Tc2
   INTEGER, INTENT(INOUT) :: Ts2
   INTEGER, INTENT(OUT) :: Tstepf
   INTEGER, INTENT(OUT) :: Tcdcmp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TC1    - time units code
   !              1 - second    4 - day
   !              2 - minute    5 - month
   !              3 - hour      6 - year
   !     TS1    - time step, in TC1 units
   !     TC2    - time units code, see TC1
   !     TS2    - time step, in TC2 units
   !     TSTEPF - time step compatability flag
   !              0 - compatible time series
   !              1 - incompatible time steps
   !     TCDCMP - flag indicating order of time steps
   !               0 - time steps are the same
   !               1 - first time step is smaller
   !               2 - second time step is smaller
   !              -1 - time units span day-month boundry

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(7), SAVE :: convdn

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA convdn/0, 60, 60, 24, 0, 12, 100/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF ((Tc1 <= 4 .AND. Tc2 > 4) .OR. (Tc1 > 4 .AND. Tc2 <= 4)) THEN
      !       time units span day-month boundry
      Tstepf = 1
      Tcdcmp = -1
   ELSE
      !       acceptable time units
      IF (Tc1/=Tc2) THEN
         !         time units not same, adjust larger to agree with smaller
         IF (Tc1 < Tc2) THEN
            Loop_1_1: DO
               !           Adjust second time units to agree with first
               Ts2 = Ts2 * convdn(Tc2)
               Tc2 = Tc2 - 1
               IF (Tc1 >= Tc2) EXIT Loop_1_1
            END DO Loop_1_1
         ELSE
            Loop_1_2: DO
               !           Adjust first time units to agree with second
               Ts1 = Ts1 * convdn(Tc1)
               Tc1 = Tc1 - 1
               IF (Tc2 >= Tc1) EXIT Loop_1_2
            END DO Loop_1_2
         END IF
      END IF

      !       Time units converted, check time step
      Tstepf = 0
      IF (Ts1 == Ts2) THEN
         !         Same time step
         Tcdcmp = 0
      ELSE IF (Ts1 < Ts2) THEN
         !         First time step smaller
         Tcdcmp = 1
         IF (mod(Ts2, Ts1)/=0) Tstepf = 1
      ELSE
         !         Second time step smaller
         Tcdcmp = 2
         IF (mod(Ts1, Ts2)/=0) Tstepf = 1
      END IF
   END IF

END SUBROUTINE cmptm2


SUBROUTINE datchk(Date, Error)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check DATE for valid entries.  For each valid element in
   !     DATE, the corresponding element in ERROR is set to zero.
   !     For each invalid element in DATE, the corresponding element
   !     in ERROR is set to one.
   !     Valid date elements are:
   !       1800 <= year   <= 2080
   !         1  <= month  <= 12
   !         1  <= day    <= 31 or as appropriate for month and year
   !         0  <= hour   <= 24
   !         0  <= minute <= 60
   !         0  <= second <= 60

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date
   INTEGER, INTENT(OUT), DIMENSION(6) :: Error

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - Date to be checked
   !     ERROR  - Array containing flags for valid DATE elements:
   !              0 - good, 1 - invalid

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ds, dy, hr, i, j, mi, mo, sc, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   yr = Date(1)
   mo = Date(2)
   dy = Date(3)
   hr = Date(4)
   mi = Date(5)
   sc = Date(6)

   i = 6
   j = 0
   CALL zipi(i, j, Error)

   !     check range on each number
   IF (yr < 1800 .OR. yr >= 2080) Error(1) = 1
   IF (mo < 1 .OR. mo > 12) THEN
      Error(2) = 1
      ds = 31
   ELSE
      ds = daymon(yr, mo)
   END IF
   IF (dy < 1 .OR. dy > ds) Error(3) = 1
   IF (hr < 0 .OR. hr > 24) Error(4) = 1
   IF (mi < 0 .OR. mi > 60) Error(5) = 1
   IF (sc < 0 .OR. sc > 60) Error(6) = 1

   !     if day or month are zero, then hour,min,sec should be zero
   IF (mo == 0 .AND. dy/=0) Error(3) = 1
   IF (mo == 0 .AND. hr/=0) Error(4) = 1
   IF (mo == 0 .AND. mi/=0) Error(5) = 1
   IF (mo == 0 .AND. sc/=0) Error(6) = 1
   IF (dy == 0 .AND. hr/=0) Error(4) = 1
   IF (dy == 0 .AND. mi/=0) Error(5) = 1
   IF (dy == 0 .AND. sc/=0) Error(6) = 1

END SUBROUTINE datchk


! SUBROUTINE datnxt is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


FUNCTION daymon(Yr, Mon)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Return the number of days in the given month for the given
   !     year, with leap year taken into account.  For an invalid
   !     month, -1 is returned.  For an invalid year and a valid month,
   !     the correct number of days is returned, with February = 28.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mon

   !  + + + ARGUMENT DEFINITIONS + + +
   !     YR     - year, valid range is 1 - 2080
   !     MON    - month, valid range is 1 - 12

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(12), SAVE :: ndamon

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i100, i4, i400

   !  + + + FUNCTIONS + + +
   INTEGER :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA ndamon/31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !JLK  CALL DCALCT(5)
   i4 = 4
   i100 = 100
   i400 = 400
   IF (Mon == 2) THEN
      IF (Yr <= 0 .OR. Yr > 9999) THEN
         !         invalid year
         daymon = 28
      ELSE IF (mod(Yr, i100) == 0) THEN
         !         check whether this is a leap year on a century boundary
         IF (mod(Yr, i400) == 0) THEN
            !           on a 400 year boundary
            daymon = 29
         ELSE
            daymon = 28
         END IF
      ELSE IF (mod(Yr, i4) == 0) THEN
         !           leap year
         daymon = 29
      ELSE
         daymon = 28
      END IF

   ELSE IF (Mon >= 1 .AND. Mon <= 12) THEN
      !       no problem
      daymon = ndamon(Mon)
   ELSE
      !       invalid month
      daymon = -1
   END IF

END FUNCTION daymon


SUBROUTINE dlimit(Dates, Ndsn, Fsls, Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Depending on the value of FSLS, find the earliest or
   !     latest date in the array of dates DATES.  CKDATE is
   !     used to determine the calendar order between dates.
   !     The dates are assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dates
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(IN) :: Fsls
   INTEGER, INTENT(OUT), DIMENSION(6) :: Date
   DIMENSION Dates(6, Ndsn)

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATES  - array of NDSN dates
   !     NDSN   - number of dates
   !     FSLS   - indicator for type of date to look for
   !              1 - finds first date
   !              2 - finds last date
   !     DATE   - depending on the value of FSLS, the first or last
   !              date in DATES

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flg, l, n

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     assume first/last
   l = 6
   CALL copyi(l, Dates, Date)
   IF (Fsls == 1) THEN
      !       find any before assumed first
      DO n = 2, Ndsn
         CALL ckdate(Date, Dates(1, n), flg)
         !           new first
         IF (flg == 1) CALL copyi(l, Dates(1, n), Date)
      END DO
   ELSE IF (Fsls == 2) THEN
      !       find any after assumed last
      DO n = 1, Ndsn
         CALL ckdate(Date, Dates(1, n), flg)
         !           new last
         IF (flg == -1) CALL copyi(l, Dates(1, n), Date)
      END DO
   END IF

END SUBROUTINE dlimit


! SUBROUTINE jdmody is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


SUBROUTINE numpts(Date1, Date2, Delt, Npts)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the number of time steps between two dates.
   !     If the second date is before the first date, a zero is
   !     returned.  The first date is assumed to be at the end
   !     of the first time step.  The dates are assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(INOUT) :: Npts

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first (start) date
   !     DATE2  - second (end) date
   !     DELT   - time step, in minutes
   !     NPTS   - number of time steps between first and second date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: edy, ehr, emi, emo, errflg, eyr, m, npd, sdy, shr, smi, smo, syr, yr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   syr = Date1(1)
   smo = Date1(2)
   sdy = Date1(3)
   shr = Date1(4)
   smi = Date1(5)
   eyr = Date2(1)
   emo = Date2(2)
   edy = Date2(3)
   ehr = Date2(4)
   emi = Date2(5)

   Npts = 0
   !     number per day
   npd = 1440 / Delt
   yr = syr
   m = smo

   !     if end date before start date, return npts of 0
   CALL ckdate(Date1, Date2, errflg)
   IF (errflg <= 0) THEN

      IF (smo < emo .OR. yr < eyr) THEN
         !         start and stop not same month
         Npts = Npts + (daymon(syr, smo) + 1 - sdy) * npd
         Loop_1_1: DO

            !         middle months
            m = m + 1
            IF (m > 12) THEN
               m = 1
               yr = yr + 1
            END IF

            IF (m == emo .AND. yr >= eyr) THEN

               !         final month
               Npts = Npts + edy * npd
               EXIT Loop_1_1
            ELSE
               Npts = Npts + daymon(yr, m) * npd
            END IF
         END DO Loop_1_1
      ELSE
         !         start and stop in the same month
         Npts = Npts + (edy + 1 - sdy) * npd
      END IF

      !       have correct number of days
      IF (npd > 1) THEN
         !         for timesteps less than one day
         !         first day
         Npts = Npts - (shr * 60 + smi) / Delt + 1
         !         last day
         Npts = Npts - ((23 - ehr) * 60 + (60 - emi)) / Delt
      END IF

   END IF

END SUBROUTINE numpts


SUBROUTINE timadd(Date1, Tcode, Tstep, Nvals, Date2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Add NVALS time steps to first date to compute second date.
   !     The first date is assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(OUT), DIMENSION(6) :: Date2

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - starting date
   !     TCODE  - time units
   !              1 - second          5 - month
   !              2 - minute          6 - year
   !              3 - hour            7 - century
   !              4 - day
   !     TSTEP  - time step in TCODE units
   !     NVALS  - number of time steps to be added
   !     DATE2  - new date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: carry, donfg, dpm, i, stpos, tdy, thr, tmn, tmo, tsc, tyr
   INTEGER, DIMENSION(6) :: datel1

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timcvt

   !     + + + HISTORY + + +
   !     jlk 00/04/12  fix problem where time was coming up 24:15:00

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !JLK  CALL DCALCT(1)
   !kmf
   !kmf  write(99,*) '      timadd:  date1 =', date1
   !kmf  write(99,*) '               date2 =', date2
   !kmf  write(99,*) '               tcode =', tcode
   !kmf  write(99,*) '               tstep =', tstep
   !kmf  write(99,*) '               nvals =', nvals
   !kmf

   !     make a local copy of start date as it might change
   DO i = 1, 6
      datel1(i) = Date1(i)
   END DO
   !kmf  IF (DATEL1(4).EQ.24) THEN
   !       convert local start date to midnight is 0 convention
   IF (Tcode < 4 .AND. datel1(4) == 24) CALL timcvt(datel1)

   tyr = datel1(1)
   tmo = datel1(2)
   tdy = datel1(3)
   thr = datel1(4)
   tmn = datel1(5)
   tsc = datel1(6)

   !     figure out how much time to add and where to start
   carry = Nvals * Tstep
   stpos = Tcode
   IF (stpos == 7) THEN
      !       the time units are centuries, convert to years
      stpos = 6
      carry = carry * 100
   END IF

   !     add the time, not changing insig. parts
   IF (stpos == 1) THEN
      !       seconds
      tsc = tsc + carry
      carry = tsc / 60
      tsc = tsc - (carry * 60)
   END IF
   IF (stpos <= 2 .AND. carry > 0) THEN
      !       minutes
      tmn = tmn + carry
      carry = tmn / 60
      tmn = tmn - (carry * 60)
   END IF
   IF (stpos <= 3 .AND. carry > 0) THEN
      !       hours
      thr = thr + carry
      carry = thr / 24
      thr = thr - (carry * 24)
      IF (thr == 0 .AND. tmn == 0 .AND. tsc == 0) THEN
         !         this is the day boundry problem
         thr = 24
         carry = carry - 1
      END IF
   END IF
   IF (stpos <= 4 .AND. carry > 0) THEN
      !       days
      tdy = tdy + carry
      IF (tdy > 28) THEN
         !         may need month/year adjustment
         donfg = 0
         Loop_1_1: DO
            !JLK        CALL DCALCT(4)
            dpm = daymon(tyr, tmo)
            IF (tdy > dpm) THEN
               !             add another month
               tdy = tdy - dpm
               tmo = tmo + 1
               IF (tmo > 12) THEN
                  tmo = 1
                  tyr = tyr + 1
               END IF
            ELSE IF (tdy <= 0) THEN
               !             subtract another month
               tmo = tmo - 1
               IF (tmo == 0) THEN
                  tyr = tyr - 1
                  tmo = 12
               END IF
               tdy = tdy - daymon(tyr, tmo)
            ELSE
               donfg = 1
            END IF
            IF (donfg/=0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      !       month and year updated here all done
   END IF

   IF (stpos >= 5) THEN
      IF (stpos == 5) THEN
         !         months
         tmo = tmo + carry
         carry = (tmo - 1) / 12
         tmo = tmo - (carry * 12)
      END IF
      !         years
      IF (stpos <= 6 .AND. carry > 0) tyr = tyr + carry

      !       check days/month
      dpm = daymon(tyr, tmo)
      IF (dpm < tdy) tdy = dpm
      IF (daymon(Date1(1), Date1(2)) == Date1(3)) tdy = dpm
   END IF

   Date2(1) = tyr
   Date2(2) = tmo
   Date2(3) = tdy
   Date2(4) = thr
   Date2(5) = tmn
   Date2(6) = tsc
   !kmf  try commenting just this part out
   !kmf  IF (DATE2(4).EQ.24) THEN
   !kmf    convert to midnight is 0 convention
   !kmf    CALL TIMCVT(DATE2)
   !kmf  END IF
   !kmf
   !kmf  write(99,*) '        done:  date2 =', date2
   !kmf

END SUBROUTINE timadd


SUBROUTINE timbak(Tcode, Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Subtract one time interval at the given units TCODE from DATE.
   !     The date is assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TCODE  - time units code
   !              1 - seconds            5 - months
   !              2 - minutes            6 - years
   !              3 - hours              7 - centuries
   !              4 - days
   !     DATE   - date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: done, i, newday

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = Tcode
   newday = 0

   100 SELECT CASE (i)
   CASE (1)
   CASE (2)

      !         minutes
      Date(5) = Date(5) - 1
      IF (Date(5) < 0) THEN
         Date(5) = 59
         i = i + 1
         done = 0
      ELSE
         done = 1
      END IF
      GOTO 200
   CASE (3)

      !         hours
      Date(4) = Date(4) - 1
      IF (Date(4) < 0) THEN
         Date(4) = 23
         i = i + 1
         done = 0
      ELSE IF (Date(4) == 0 .AND. Date(5) == 0 .AND. Date(6) == 0) THEN
         Date(4) = 24
         i = i + 1
         done = 0
      ELSE
         done = 1
      END IF
      GOTO 200
   CASE (4)

      !         days
      Date(3) = Date(3) - 1
      IF (Date(3) <= 0) THEN
         newday = 1
         i = i + 1
         done = 0
      ELSE
         done = 1
      END IF
      GOTO 200
   CASE (5)

      !         months
      Date(2) = Date(2) - 1
      IF (Date(2) <= 0) THEN
         Date(2) = 12
         i = i + 1
         done = 0
      ELSE
         done = 1
      END IF
      GOTO 200
   CASE (6)

      !         years
      Date(1) = Date(1) - 1
      done = 1
      GOTO 200
   CASE (7)

      !         centuries
      Date(1) = Date(1) - 100
      done = 1
      GOTO 200
   END SELECT

   !         seconds
   Date(6) = Date(6) - 1
   IF (Date(6) < 0) THEN
      Date(6) = 59
      i = i + 1
      done = 0
   ELSE
      done = 1
   END IF

   200 IF (done == 0) GOTO 100

   IF (newday == 1) Date(3) = daymon(Date(1), Date(2))

END SUBROUTINE timbak


FUNCTION timchk(Date1, Date2)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the calendar order of two dates.
   !     The dates are assumed to be valid.
   !     TIMCHK = 1 if DATE1 < DATE2
   !            = 0 if DATE1 = DATE2
   !            =-1 if DATE1 > DATE2

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, DIMENSION(6) :: Date1
   INTEGER, DIMENSION(6) :: Date2

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first date
   !     DATE2  - second date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(6) :: edat, sdat
   INTEGER :: edy, ehr, emn, emo, esc, eyr, i, len, sdy, shr, smn, smo, ssc, syr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(sdat(1), syr), (sdat(2), smo), (sdat(3), sdy), (sdat(4), shr), &
         & (sdat(5), smn), (sdat(6), ssc)
   EQUIVALENCE(edat(1), eyr), (edat(2), emo), (edat(3), edy), (edat(4), ehr), &
         & (edat(5), emn), (edat(6), esc)

   !  + + + FUNCTIONS + + +
   INTEGER :: timchk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timcnv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !JLK  CALL DCALCT(3)
   !     make a copy of the dates
   len = 6
   CALL copyi(len, Date1, sdat)
   CALL copyi(len, Date2, edat)
   !     convert dates to old format
   CALL timcnv(sdat)
   CALL timcnv(edat)

   !     ***************************
   !     how about trying this??? jlk 9/95 - 35% slower in wdtget test
   !     CALL CKDATE (EDAT,SDAT,I)
   !     instead of the rest of this wonderful code
   !     ***************************

   !     check years
   IF (syr < eyr) THEN
      i = 1
   ELSE IF (syr > eyr) THEN
      i = -1
   ELSE IF (smo < emo) THEN
      !     checking months
      i = 1
   ELSE IF (smo > emo) THEN
      i = -1
   ELSE IF (sdy < edy) THEN
      !     checking days
      i = 1
   ELSE IF (sdy > edy) THEN
      i = -1
   ELSE IF (shr < ehr) THEN
      !     checking hours
      i = 1
   ELSE IF (shr > ehr) THEN
      i = -1
   ELSE IF (smn < emn) THEN
      !     checking minutes
      i = 1
   ELSE IF (smn > emn) THEN
      i = -1
   ELSE IF (ssc < esc) THEN
      !     checking seconds
      i = 1
   ELSE IF (ssc > esc) THEN
      i = -1
   ELSE
      i = 0
   END IF

   timchk = i

END FUNCTION timchk


SUBROUTINE timcnv(Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a date that uses the midnight convention of 00:00
   !     to the convention 24:00.  For example, 1982/10/01 00:00:00
   !     would be converted to the date 1982/09/30 24:00:00.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date being converted

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Date(4) == 0) THEN
      IF (Date(5) == 0 .AND. Date(6) == 0) THEN
         !         date using new day boundry convention, convert to old
         Date(4) = 24
         Date(3) = Date(3) - 1
         IF (Date(3) == 0) THEN
            Date(2) = Date(2) - 1
            IF (Date(2) == 0) THEN
               Date(1) = Date(1) - 1
               Date(2) = 12
            END IF
            Date(3) = daymon(Date(1), Date(2))
         END IF
      END IF
   END IF

END SUBROUTINE timcnv


SUBROUTINE timcvt(Date)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Convert a date that uses the midnight convention of 24:00
   !     to the convention 00:00.  For example, 1982/09/30 24:00:00
   !     would be converted to the date 1982/10/01 00:00:00.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT), DIMENSION(6) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date being converted

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + HISTORY + + +
   !     jlk  00/04/13  check hour 24 but now ignore value for
   !                    minute and second.

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !jlk  IF (DATE(4).EQ.24 .AND. DATE(5).EQ.0 .AND. DATE(6).EQ.0) THEN
   IF (Date(4) == 24) THEN
      !       old midnight convention, convert to new
      Date(4) = 0
      Date(3) = Date(3) + 1
      IF (Date(3) > daymon(Date(1), Date(2))) THEN
         !         month boundry
         Date(3) = 1
         Date(2) = Date(2) + 1
         IF (Date(2) > 12) THEN
            !           year boundry
            Date(2) = 1
            Date(1) = Date(1) + 1
         END IF
      END IF
   END IF

END SUBROUTINE timcvt


SUBROUTINE timdif(Date1, Date2, Tcode, Tstep, Nvals)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the number of time steps between two dates.  Part
   !     intervals at a time step less than TCODE and TSSTEP are not
   !     included.  If the second date is before the first date, or the
   !     second date is the same as the first date, the number of time
   !     steps will be returned as 0.  Dates are assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, INTENT(IN) :: Tstep
   INTEGER, INTENT(INOUT) :: Nvals

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first (starting) date
   !     DATE2  - second (ending) date
   !     TCODE  - time units code
   !              1 - seconds     5 - months
   !              2 - minutes     6 - years
   !              3 - hours       7 - centuries
   !              4 - days
   !     TSTEP  - time step in TCODE units
   !     NVALS  - number of time steps between DATE1 and DATE2

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg, len, nadj, ndays
   INTEGER, DIMENSION(6) :: tmpend, tmpstr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: daymon, timchk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timadd, timcnv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !JLK  CALL DCALCT(2)
   IF (timchk(Date1, Date2) == 1) THEN
      !       end date follows start date, make temp copies of dates
      len = 6
      CALL copyi(len, Date1, tmpstr)
      CALL copyi(len, Date2, tmpend)

      !       convert dates to old format
      CALL timcnv(tmpstr)
      CALL timcnv(tmpend)

      SELECT CASE (Tcode)
      CASE (1)
      CASE (2)
      CASE (3)
      CASE (4)
      CASE (5)

         !         months
         Nvals = ((tmpend(1) - tmpstr(1)) * 12 + tmpend(2) - tmpstr(2)) / Tstep

         donfg = 0
         GOTO 50
      CASE (6)

         !         years
         Nvals = (tmpend(1) - tmpstr(1)) / Tstep
         donfg = 0
         GOTO 50
      CASE (7)

         !         centuries
         Nvals = (tmpend(1) - tmpstr(1)) / (Tstep * 100)
         donfg = 0
         GOTO 50
      END SELECT
      !         figure out how many days
      donfg = 0
      ndays = -tmpstr(3)
      Loop_1_1: DO
         IF (tmpstr(1) < tmpend(1) .OR. (tmpstr(1) == tmpend(1) .AND. tmpstr(2) < tmpend(2))) THEN
            ndays = ndays + daymon(tmpstr(1), tmpstr(2))
            tmpstr(2) = tmpstr(2) + 1
            IF (tmpstr(2) == 13) THEN
               tmpstr(2) = 1
               tmpstr(1) = tmpstr(1) + 1
            END IF
         ELSE
            donfg = 1
         END IF
         IF (donfg/=0) THEN
            ndays = ndays + tmpend(3)

            IF (Tcode == 1) THEN
               !           seconds
               Nvals = ((((ndays * 24) + tmpend(4) - tmpstr(4)) * 60 + tmpend(5) - tmpstr &
                     (5)) * 60 + tmpend(6) &
                     & - tmpstr(6)) / Tstep
            ELSE IF (Tcode == 2) THEN
               !           minutes
               Nvals = (((ndays * 24) + tmpend(4) - tmpstr(4)) * 60 + tmpend(5) - tmpstr(5)) / Tstep
            ELSE IF (Tcode == 3) THEN
               !           hours
               Nvals = ((ndays * 24) + tmpend(4) - tmpstr(4)) / Tstep
            ELSE IF (Tcode == 4) THEN
               !           days
               Nvals = ndays / Tstep
            END IF
            donfg = 0
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
      50 Loop_1_2: DO
         CALL timadd(Date1, Tcode, Tstep, Nvals, tmpend)
         nadj = timchk(Date2, tmpend)
         IF (nadj == 1 .AND. Nvals >= 1) THEN
            !           estimate too high
            Nvals = Nvals - 1
         ELSE
            !           estimate ok
            donfg = 1
         END IF
         IF (donfg/=0) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE
      !       end date is the same as or before start date
      Nvals = 0
   END IF

END SUBROUTINE timdif


SUBROUTINE timdfx(Date1, Date2, Nvals, Tcode, Tstep)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the number of values between two dates, including
   !     units and time step.  First tries at one year time step, then
   !     TCODE is decreased by one and tried again until the exact
   !     time difference is determined.  Dates are assumed to be valid.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(6) :: Date1
   INTEGER, INTENT(IN), DIMENSION(6) :: Date2
   INTEGER(KIND=INT32), INTENT(OUT) :: Nvals
   INTEGER, INTENT(INOUT) :: Tcode
   INTEGER, INTENT(OUT) :: Tstep

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - first (starting) date
   !     DATE2  - second (ending) date
   !     NVALS  - number of values at the output TSTEP and TCODE
   !     TCODE  - time units code
   !              1 - seconds     5 - months
   !              2 - minutes     6 - years
   !              3 - hours       7 - centuries
   !              4 - days
   !     TSTEP  - time step in TCODE units

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg
   INTEGER, DIMENSION(6) :: timtmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL timadd, timdif

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Tcode = 6
   Tstep = 1
   donfg = 0
   Loop_1_1: DO

      CALL timdif(Date1, Date2, Tcode, Tstep, Nvals)
      CALL timadd(Date1, Tcode, Tstep, Nvals, timtmp)
      IF (timchk(Date2, timtmp) == 0) THEN
         !         we have call exact units, etc
         donfg = 1
      ELSE
         !         try again with shorter units
         Tcode = Tcode - 1
         !y2k      IF (TCODE.EQ.0) WRITE (*,*) 'BAD TIMDFX',DATE1,DATE2
         IF (Tcode == 0) THEN
            !           problem with dates
            WRITE(*, *) "BAD TIMDFX", Date1, Date2
            donfg = 1
         END IF
      END IF

      IF (donfg/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE timdfx


! SUBROUTINE dtmcmn is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


SUBROUTINE datcmn(Ndat, Strt, Stop, Sdat, Edat, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine the time period common to a number of pairs of dates.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ndat
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Strt
   INTEGER, INTENT(IN), DIMENSION(6, Ndat) :: Stop
   INTEGER, INTENT(OUT), DIMENSION(6) :: Sdat
   INTEGER, INTENT(OUT), DIMENSION(6) :: Edat
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NDAT   - number of pairs of dates
   !     STRT   - array of beginning dates
   !     STOP   - array of ending dates
   !     SDAT   - common starting data
   !     EDAT   - common ending date
   !     RETCOD - return code
   !               0 - there is a common time period
   !              -1 - there is no common time period

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   !     INTEGER   I, J

   INTEGER, DIMENSION(6, 2) :: date
   INTEGER :: fsls, len, retc, zip

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, copyi, dlimit, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     write(*,*) 'DATCMN',NDAT
   !     DO I= 1,NDAT
   !       WRITE(*,*) '  STRT',I,(STRT(J,I),J=1,4)
   !     END DO
   !     get latest start date
   fsls = 2
   CALL dlimit(Strt, Ndat, fsls, date(1, 1))
   !     WRITE(*,*) '  LAST',FSLS,(DATE(J,1),J=1,4)
   !     DO I= 1,NDAT
   !       WRITE(*,*) '  STOP',I,(STOP(J,I),J=1,4)
   !     END DO
   !     get earliest end date
   fsls = 1
   CALL dlimit(Stop, Ndat, fsls, date(1, 2))
   !     WRITE(*,*) '  FRST',FSLS,(DATE(J,2),J=1,4)
   !     is start data before end date?
   CALL ckdate(date(1, 1), date(1, 2), retc)
   IF (retc == -1) THEN
      !       common start date before common end date, as hoped for
      len = 6
      CALL copyi(len, date(1, 1), Sdat)
      CALL copyi(len, date(1, 2), Edat)
      Retcod = 0
   ELSE
      !       begin and end the same (0) or common start after common end (1)
      len = 6
      zip = 0
      CALL zipi(len, zip, Sdat)
      CALL zipi(len, zip, Edat)
      Retcod = -1
   END IF
   !     WRITE(*,*) '  CHCK',RETC,RETCOD

END SUBROUTINE datcmn


! SUBROUTINE gtmonc is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


! SUBROUTINE dhleap is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


! SUBROUTINE dhbegn is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


! SUBROUTINE dhincr is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


! SUBROUTINE dbndry is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


! SUBROUTINE dcalct is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'


FUNCTION dhlpyr(Year)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determine if year provided is a leap year.  A 2-digit
   !     year is assumed to be in the first century and not just
   !     an abbreviation for the current century.  Recognizes
   !     400-century as leap year.
   !     DHLPYR = 0 - when year is a leap year
   !              1 - when year is 1 year past leap year
   !              2 - when year is 2 years past leap year
   !              3 - when year is 3 years past leap year

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Year

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: leap

   !  + + + FUNCTIONS + + +
   INTEGER :: dhlpyr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !     + + + ARGUMENT DEFININTIONS + + +
   !     YEAR   - calendar year

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (mod(Year, 4) == 0 .AND. (mod(Year, 100)/=0 .OR. mod(Year, 400) == 0)) THEN
      !       leap year
      leap = 0
   ELSE IF (mod(Year + 1, 4) == 0 .AND. (mod(Year + 1, 100)/=0 .OR. mod(Year + 1, 400) == 0)) THEN
      !       leap year is the next year
      leap = 1
   ELSE IF (mod(Year + 2, 4) == 0 .AND. (mod(Year + 2, 100)/=0 .OR. mod(Year + 2, 400) == 0)) THEN
      !       leap year is two years later
      leap = 2
   ELSE IF (mod(Year + 3, 4) == 0 .AND. (mod(Year + 3, 100)/=0 .OR. mod(Year + 3, 400) == 0)) THEN
      !       leap year is three years later
      leap = 3
   END IF

   dhlpyr = leap

END FUNCTION dhlpyr


! SUBROUTINE sbndry is unused by hspf90 and was moved to 'unused_by_hspf90/UTDATE.F90'
