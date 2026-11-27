!

SUBROUTINE chkdss(Messu, Msgfl, Ecount)
   USE hspf_dss_file_state, ONLY: maxdss, &
         dssopn, &
         ifltab
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     Checks each open dss file for correct version

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu, Msgfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     ECOUNT - count of errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp, iret, i, i4
   CHARACTER(LEN=4) :: citem, cfvers

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA citem/"FVER"/

   !  + + + EXTERNALS + + +
   EXTERNAL zinqir, omstc, omsti, omsg

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 209
   i4 = 4

   DO i = 1, maxdss
      IF (dssopn(i)/=0) THEN
         !         file is open - check version
         CALL zinqir(ifltab(1, i), citem, cfvers, iret)

         IF (cfvers(1:1)/="6") THEN
            !           error - incorrect DSS version number
            CALL omsti(i)
            CALL omstc(i4, cfvers)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF
   END DO

END SUBROUTINE chkdss


SUBROUTINE tim2ch(Sdate, Cdate, Ctime, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     converts an HSPF-style date to a DSS-style character
   !     date.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdate
   CHARACTER(20), INTENT(OUT) :: Cdate
   CHARACTER(4), INTENT(OUT) :: Ctime
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, n
   INTEGER, DIMENSION(5) :: ldate

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: m2ihm

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, ymddat, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 5
   CALL copyi(i, Sdate, ldate)

   i = 20
   CALL zipc(i, blnk, Cdate)

   i = 4
   CALL ymddat(ldate(1), ldate(2), ldate(3), i, Cdate, n, Retcod)

   IF (Retcod == 0) THEN
      !       no error in year/month/day of date
      n = 60 * (ldate(4) - 1) + ldate(5)
      i = m2ihm(n, Ctime)
      !         error in hour/minute
      IF (i < 0) Retcod = i
   END IF

END SUBROUTINE tim2ch


SUBROUTINE ch2tim(Cdate, Ctime, Hdate, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     converts a DSS-style character date to an HSPF-style
   !     date.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(20), INTENT(IN) :: Cdate
   CHARACTER(4), INTENT(IN) :: Ctime
   INTEGER, INTENT(OUT), DIMENSION(5) :: Hdate
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i
   INTEGER, DIMENSION(5) :: ldate

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: ihm2m

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, datymd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL datymd(Cdate, ldate(1), ldate(2), ldate(3), Retcod)

   IF (Retcod == 0) THEN
      !       no error in cdate
      i = ihm2m(Ctime)
      IF (i > 0) THEN
         !         ctime is valid - note that ctime of '0000' is not valid for
         !         HSPF, and cannot be created by tim2ch or addcdt
         ldate(4) = (i - 1) / 60 + 1
         ldate(5) = i - 60 * (ldate(4) - 1)

         i = 5
         CALL copyi(i, ldate, Hdate)
      ELSE
         !         error in ctime
         Retcod = i
      END IF
   END IF

END SUBROUTINE ch2tim


SUBROUTINE addcdt(Delt, Nvals, Cdate, Ctime)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Increments a DSS-style character date and time by a given number
   !     of minutes.  Increment can be forward or backward (positive or
   !     negative).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Nvals
   CHARACTER(20), INTENT(INOUT) :: Cdate
   CHARACTER(4), INTENT(INOUT) :: Ctime

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blank
   INTEGER, SAVE :: i0

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ejul, emin, i, sjul, smin

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: ihm2m, inctim, m2ihm

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0/0/
   DATA blank/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL datjul, juldat, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     convert to julian
   CALL datjul(Cdate, sjul, i)
   smin = ihm2m(Ctime)

   !     increment julian
   i = inctim(Delt, i0, Nvals, sjul, smin, ejul, emin)

   !     convert back to character
   i = 20
   CALL zipc(i, blank, Cdate)
   i = 4
   CALL juldat(ejul, i, Cdate, i)
   i = m2ihm(emin, Ctime)

END SUBROUTINE addcdt


SUBROUTINE dssclo
   USE hspf_dss_file_state, ONLY: maxdss, &
         dssopn, &
         ifltab
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   !*** End of declarations

   !  + + + PURPOSE + + +
   !     Closes all open DSS files.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zclose

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, maxdss
      !         file must be closed properly
      IF (dssopn(i)/=0) CALL zclose(ifltab(1, i))
   END DO

END SUBROUTINE dssclo
