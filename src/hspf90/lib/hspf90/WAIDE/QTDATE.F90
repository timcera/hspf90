!

SUBROUTINE dates(Delt, Flag, Dlen, Strt, Stop, Nval, Tbuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Based on the value of FLAG, this routine gets a start and/or
   !     end date.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Flag
   INTEGER, INTENT(IN) :: Dlen
   INTEGER, INTENT(OUT), DIMENSION(Dlen) :: Strt
   INTEGER, INTENT(OUT), DIMENSION(Dlen) :: Stop
   INTEGER, INTENT(IN) :: Nval
   CHARACTER(1), INTENT(INOUT), DIMENSION(80) :: Tbuf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - time step, in minutes (optional)
   !     FLAG   - retrieval flag
   !              0 - date
   !              1 - begin date
   !              2 - end date
   !              3 - begin and end date
   !     DLEN   - length of date string
   !              1 - year only
   !              2 - year, month
   !              3 - year, month, day
   !              4 - year, month, day, hour
   !              5 - year, month, day, hour, minute
   !              6 - year, month, day, hour, minute, second
   !     STRT   - starting date
   !     STOP   - ending date
   !     NVAL   - number of time steps (optional, requires 0<DELT<=1440)
   !     TBUF   - character string containing the requested dates,
   !              in the format ( 2( A4, 5( 1X, A2 ), 3X ) )

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, err1, err2, i, inum, izero, rnum, sclu, sgrp1, sgrp2
   INTEGER, DIMENSION(1, 3, 1) :: cval
   INTEGER, DIMENSION(12) :: err, ival
   REAL, DIMENSION(1) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckdate, datchk, initm, numpts, prntxt, qrespm, zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 28

   sgrp1 = 13 + Flag
   IF (Flag == 3) THEN
      inum = 12
   ELSE
      inum = Dlen
   END IF
   rnum = 1
   cnum = 1
   i = 12
   izero = 0
   CALL zipi(i, izero, err)

   !     initialize date arrays
   CALL initm(inum, rnum, cnum, ival, rval, cval)

   IF (Strt(1) > 0 .AND. Strt(1) < 2021) THEN
      !       fill IVAL with user supplied defaults
      DO i = 1, Dlen
         ival(i) = Strt(i)
         IF (Flag == 3) ival(i + 6) = Stop(i)
      END DO
      !       set default hours and minutes
   ELSE IF (Delt >= 1440 .OR. Delt <= 0) THEN
      !         daily time step
      ival(4) = 0
      ival(5) = 0
      ival(6) = 0
      ival(10) = 0
      ival(11) = 0
      ival(12) = 0
   ELSE
      !         time step less than daily
      IF (ival(4) + Strt(5) == 0) THEN
         ival(4) = Delt / 60
         ival(5) = Delt - ival(4) * Delt
         ival(6) = 0
      END IF
      IF (ival(10) + ival(11) == 0) THEN
         ival(10) = 24
         ival(11) = 0
         ival(12) = 0
      END IF
   END IF
   Loop_1_1: DO

      CALL qrespm(MESSFL, sclu, sgrp1, inum, rnum, cnum, ival, rval, cval, Tbuf)

      !       check validity of dates
      err1 = 0
      err2 = 0
      CALL datchk(ival, err)
      IF (Flag == 3) THEN
         CALL datchk(ival(7), err(7))
         CALL ckdate(ival(1), ival(7), err2)
      END IF
      DO i = 1, Dlen
         err1 = err1 + err(i) + err(i + 6)
      END DO

      IF (err1/=0 .OR. err2 == 1) THEN

         !         error in dates, reenter
         sgrp2 = 17
         CALL prntxt(MESSFL, sclu, sgrp2)
      END IF
      IF (err1 == 0 .AND. err2/=1) THEN

         !       determine number of time steps between dates
         IF (Delt > 0 .AND. Delt <= 1440 .AND. Flag == 3) CALL numpts(ival(1), ival(7), Delt, Nval)

         !     fill start and stop arrays
         DO i = 1, Dlen
            Strt(i) = ival(i)
            IF (Flag == 3) Stop(i) = ival(i + 6)
         END DO
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE dates


SUBROUTINE datesq(Dlen, Strt, Stop)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine is Jack's and just calls Kate's DATES routine
   !     after a flag is set.  It helps Jack meet his monthly
   !     routine quota.
   !     It gets begin and end dates of length DLEN from the user.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dlen
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Strt
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Stop

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DLEN   - length of dates
   !     STRT   - start date
   !     STOP   - end date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, flag, nval
   CHARACTER(1), DIMENSION(80) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dates

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delt = 0
   flag = 3
   CALL dates(delt, flag, Dlen, Strt, Stop, nval, tbuf)

END SUBROUTINE datesq


SUBROUTINE datest(Dlen, Strt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine gets a date of length DLEN.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dlen
   INTEGER, DIMENSION(Dlen), INTENT(INOUT) :: Strt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DLEN   - length of date
   !     STRT   - start date

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, flag, nval
   INTEGER, DIMENSION(6) :: stop
   CHARACTER(1), DIMENSION(80) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL dates

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delt = 0
   flag = 0
   CALL dates(delt, flag, Dlen, Strt, stop, nval, tbuf)

END SUBROUTINE datest


SUBROUTINE gttstu(Wndnam, Tsstep, Tunits)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine asks the user to enter a time step and time units.
   !     The input values are checked for a valid combination.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER, INTENT(INOUT) :: Tsstep
   INTEGER, INTENT(INOUT) :: Tunits

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TSSTEP - time step of data in TUNITS units
   !              input as default
   !              outputs users answer
   !     TUNITS - time units, input default
   !              1 - seconds       4 - day
   !              2 - minutes       5 - month
   !              3 - hours         6 - year
   !     WNDNAM - window name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +
   REAL, DIMENSION(1), SAVE :: dumr
   INTEGER, SAVE :: lenc, leni, lenr, otflg, sgrp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: good, sclu, ts
   CHARACTER(1), DIMENSION(80) :: tbuff
   INTEGER, DIMENSION(1, 3) :: tu

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA sgrp, leni, lenr, lenc, dumr, otflg/18, 1, 1, 1, 0.0, 1/

   !  + + + EXTERNALS + + +
   EXTERNAL cktstu, qrespm, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 28

   !     set users defaults if available
   IF (Tunits > 0 .AND. Tunits < 7) THEN
      !       valid time unit
      tu(1, 1) = Tunits
   ELSE
      !       invalid time unit, set to default
      tu(1, 1) = -999
   END IF
   IF (Tsstep > 0 .AND. Tsstep < 3601) THEN
      !       assume good time step
      ts = Tsstep
   ELSE
      !       invalid time step, set to default
      ts = -999
   END IF
   Loop_1_1: DO
      !       get time step and time units
      CALL zwnset(Wndnam)
      CALL qrespm(MESSFL, sclu, sgrp, leni, lenr, lenc, [ts], dumr, tu, tbuff)
      !       check that combination of time step and unit is valid
      CALL cktstu(ts, tu(1, 1), otflg, Wndnam, good)
      IF (good == 0) THEN

         Tunits = tu(1, 1)
         Tsstep = ts
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE gttstu


SUBROUTINE cktstu(Tsstep, Tunits, Otflg, Wndnam, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine checks time step and units for compatility.
   !     If they are not compatible and the output flag is 1,
   !     the allowable time steps for the given time units will
   !     be output to the terminal.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tsstep
   INTEGER, INTENT(IN) :: Tunits
   INTEGER, INTENT(IN) :: Otflg
   CHARACTER(*), INTENT(IN) :: Wndnam
   INTEGER, INTENT(INOUT) :: Retc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TSSTEP - time step, in TUNITS units
   !     TUNITS - time units
   !              1 - seconds      4 - days
   !              2 - minutes      5 - months
   !              3 - hours        6 - years
   !     OTFLG  - output flag for output of error message
   !              0 - don't print error message
   !              1 - print error message
   !     RETC   - return code
   !              0 - compatible time step and time units
   !              1 - incompatible time step and time units
   !              2 - invalid time units, timestep not checked
   !     WNDNAM - window name

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +
   INTEGER, DIMENSION(6), SAVE :: nts, sts
   INTEGER, DIMENSION(55), SAVE :: ts

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i0, i1, in, j, n, sclu, sgrp
   CHARACTER(30) :: lwndnm

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   !                 sc  mn  hr  dy  mo  yr
   DATA nts/24, 19, 8, 1, 2, 1/
   DATA sts/32, 13, 5, 4, 2, 1/
   DATA ts/1, 1, 12, 1, 1, 24, 12, 2, 3, 6, 4, 8, 1, 5, 15, 30, 60, 1440, 10, 2, 3, 4, 6, 10, 12, &
         & 20, 120, 180, 240, 480, 720, 30, 10, 1, 5, 2, 3, 4, 6, 12, 15, 20, 60, 90, 120, 180, &
         & 240, 300, 360, 600, 720, 900, 1200, 1800, 3600/

   !  + + + EXTERNALS + + +
   EXTERNAL pmxtxi, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 28
   i0 = 0
   i1 = 1

   Retc = 1
   IF (Tunits < 1 .OR. Tunits > 6) THEN
      !       invalid time units
      Retc = 2
      sgrp = 26
      n = 1
      lwndnm = Wndnam(1:zlntxt(Wndnam)) // " Problem"
      CALL zwnset(lwndnm)
      CALL pmxtxi(MESSFL, sclu, sgrp, i1, i0, i0, n, Tunits)
   ELSE
      !       valid time units, check compatibility
      j = sts(Tunits)
      n = nts(Tunits)
      i = j - 1
      in = i + n
      Loop_1_1: DO
         i = i + 1
         IF (Tsstep == ts(i)) Retc = 0
         IF (Retc/=1 .OR. i >= in) THEN
            IF (Retc == 1 .AND. Otflg == 1) THEN
               !         write out acceptable time steps
               sgrp = 19 + Tunits - 1
               lwndnm = Wndnam(1:zlntxt(Wndnam)) // " Problem"
               CALL zwnset(lwndnm)
               CALL pmxtxi(MESSFL, sclu, sgrp, i1, i0, i0, n, ts(i1))
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE cktstu
