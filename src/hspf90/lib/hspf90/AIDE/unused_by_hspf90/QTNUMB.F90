!     qtnumb.f 2.1 9/4/91

SUBROUTINE qrspui(Umesfl, Sclu, Sgrp, Imin, Imax, Idef, Ival)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, DIMENSION(1) :: Imin
   INTEGER, DIMENSION(1) :: Imax
   INTEGER, DIMENSION(1) :: Idef
   INTEGER :: Ival
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   REAL(KIND=REAL64), DIMENSION(1) :: ddum
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   REAL, DIMENSION(1) :: rdum
   EXTERNAL qrespi, qscset
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses are supplied by the user to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are integer
   !  numbers and the valid responses are checked against a minimum and
   !  maximum that are supplied by the user.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  IMIN   - user defined minimum value
   !  IMAX   - user defined maximum value
   !  IDEF   - user defined default value
   !  IVAL   - users response

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECFICATIONS + + +

   i1 = 1
   idum(1) = 0
   idum1(1) = 1
   rdum(1) = 0.0
   ddum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, Imin, Imax, Idef, rdum, rdum, rdum, ddum, ddum, ddum, idum, &
         & idum, idum, idum1, blnk)

   CALL qrespi(Umesfl, Sclu, Sgrp, Ival)

END SUBROUTINE qrspui


SUBROUTINE qrespi(Umesfl, Sclu, Sgrp, Ival)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXFLD.INC'
   INCLUDE 'CSCREN.INC'
   INCLUDE 'ZCNTRL.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER :: Ival
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: crintx, lenstr, strfnd
   INTEGER :: i, i4, iret, j, lflen, nodat, retcod, sglchr
   CHARACTER(1), DIMENSION(4), SAVE :: none
   EXTERNAL flseti, wmsgtp, zedt0m, zljust
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses in the message file are used to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are integer
   !  numbers and the valid responses are checked against a minimum and
   !  maximum that are on the message file.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  IVAL   - users response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA none/"n", "o", "n", "e"/

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   i4 = 4
   nodat = -999
   Loop_1_1: DO

      !     get needed info from WDM file
      CALL wmsgtp(Umesfl, Sclu, Sgrp, i, retcod)
      !     set field value if needed
      CALL flseti(IDef(1), FLen(1), Ival, ZMntx1(SCol(1), FLin(1)))
      CALL zedt0m(sglchr, iret)
      !     go back on oops
      IF (iret/=-1) THEN

         IF (retcod == 0) THEN
            !           all ok
            i = SCol(1)
            j = SCol(1) + FLen(1) - 1
            CALL zljust(ZMntxt(FLin(1))(i:j))
            lflen = lenstr(FLen(1), ZMntx1(i, FLin(1)))
            IF (lflen > 0) THEN
               !              string to process
               IF (strfnd(FLen(1), ZMntx1(i, FLin(1)), i4, none) == 0) THEN
                  !                 convert value in text to variable
                  Ival = crintx(lflen, ZMntx1(i, FLin(1)))
               ELSE
                  !                 current value is 'none', set to -999
                  Ival = nodat
               END IF
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qrespi


SUBROUTINE qrspur(Umesfl, Sclu, Sgrp, Rmin, Rmax, Rdef, Rval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL, DIMENSION(1) :: Rmin
   REAL, DIMENSION(1) :: Rmax
   REAL, DIMENSION(1) :: Rdef
   REAL :: Rval
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   REAL(KIND=REAL64), DIMENSION(1) :: ddum
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   EXTERNAL qrespr, qscset
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses are supplied by the user to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are integer
   !  numbers and the valid responses are checked against a minimum and
   !  maximum that are supplied by the user.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  RMIN   - user defined minimum value
   !  RMAX   - user defined maximum value
   !  RDEF   - user defined default value
   !  RVAL   - users response

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECFICATIONS + + +

   i1 = 1
   idum1(1) = 1
   idum(1) = 0
   ddum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, idum, idum, idum, Rmin, Rmax, Rdef, ddum, ddum, ddum, idum, &
         & idum, idum, idum1, blnk)

   CALL qrespr(Umesfl, Sclu, Sgrp, Rval)

END SUBROUTINE qrspur


SUBROUTINE qrespr(Umesfl, Sclu, Sgrp, Rval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXFLD.INC'
   INCLUDE 'CSCREN.INC'
   INCLUDE 'ZCNTRL.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL :: Rval
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: chrdec
   INTEGER :: i, i4, iret, j, lflen, retcod, sglchr
   INTEGER, EXTERNAL :: lenstr, strfnd
   REAL :: nodat
   CHARACTER(1), DIMENSION(4), SAVE :: none
   EXTERNAL flsetr, wmsgtp, zedt0m, zljust
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses in the message file are used to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are decimal
   !  numbers and the valid responses are checked against a minimum and
   !  maximum that are on the message file.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing question
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  RVAL   - value of users response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA none/"n", "o", "n", "e"/

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   i4 = 4
   nodat = -999.0
   Loop_1_1: DO

      !     get needed info from WDM file
      CALL wmsgtp(Umesfl, Sclu, Sgrp, i, retcod)
      !     set field value if needed
      CALL flsetr(RDef(1), FLen(1), Rval, ZMntx1(SCol(1), FLin(1)))
      CALL zedt0m(sglchr, iret)
      !     go back up on oops
      IF (iret/=-1) THEN
         IF (retcod == 0) THEN
            !           all ok
            i = SCol(1)
            j = SCol(1) + FLen(1) - 1
            CALL zljust(ZMntxt(FLin(1))(i:j))
            lflen = lenstr(FLen(1), ZMntx1(i, FLin(1)))
            IF (lflen > 0) THEN
               !              string to process
               IF (strfnd(FLen(1), ZMntx1(i, FLin(1)), i4, none) == 0) THEN
                  !                 convert value in text to variable
                  Rval = chrdec(lflen, ZMntx1(i, FLin(1)))
               ELSE
                  !                 current value is 'none', set to -999.
                  Rval = nodat
               END IF
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qrespr


SUBROUTINE qrspud(Umesfl, Sclu, Sgrp, Dmin, Dmax, Ddef, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL(KIND=REAL64), DIMENSION(1) :: Dmin
   REAL(KIND=REAL64), DIMENSION(1) :: Dmax
   REAL(KIND=REAL64), DIMENSION(1) :: Ddef
   REAL(KIND=REAL64) :: Dval
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   REAL, DIMENSION(1) :: rdum
   EXTERNAL qrespd, qscset
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses are supplied by the user to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are integer
   !  numbers and the valid responses are checked against a minimum and
   !  maximum that are supplied by the user.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  DMIN   - user defined minimum value
   !  DMAX   - user defined maximum value
   !  DDEF   - user defined default value
   !  DVAL   - users response

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECFICATIONS + + +

   i1 = 1
   idum1(1) = 1
   idum(1) = 0
   rdum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, idum, idum, idum, rdum, rdum, rdum, Dmin, Dmax, Ddef, idum, &
         & idum, idum, idum1, blnk)

   CALL qrespd(Umesfl, Sclu, Sgrp, Dval)

END SUBROUTINE qrspud


SUBROUTINE qrespd(Umesfl, Sclu, Sgrp, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXFLD.INC'
   INCLUDE 'CSCREN.INC'
   INCLUDE 'ZCNTRL.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Umesfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL(KIND=REAL64) :: Dval
   !
   ! Local variable declarations
   !
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER :: i, i4, iret, j, lflen, retcod, sglchr
   INTEGER, EXTERNAL :: lenstr, strfnd
   REAL(KIND=REAL64) :: nodat
   CHARACTER(1), DIMENSION(4), SAVE :: none
   EXTERNAL flsetd, wmsgtp, zedt0m, zljust
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses in the message file are used to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are double
   !  precision numbers and the valid responses are checked against a
   !  minimum and maximum that are on the message file.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing question
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  DVAL   - value of users response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA none/"n", "o", "n", "e"/

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   i4 = 4
   nodat = -999.0
   Loop_1_1: DO

      !     get needed info from WDM file
      CALL wmsgtp(Umesfl, Sclu, Sgrp, i, retcod)
      !     set field value if needed
      CALL flsetd(DDef(1), FLen(1), Dval, ZMntx1(SCol(1), FLin(1)))
      CALL zedt0m(sglchr, iret)
      !     back up on oops
      IF (iret/=-1) THEN
         IF (retcod == 0) THEN
            !           all ok
            i = SCol(1)
            j = SCol(1) + FLen(1) - 1
            CALL zljust(ZMntxt(FLin(1))(i:j))
            lflen = lenstr(FLen(1), ZMntx1(i, FLin(1)))
            IF (lflen > 0) THEN
               !              string to process
               IF (strfnd(FLen(1), ZMntx1(i, FLin(1)), i4, none) == 0) THEN
                  !                 convert value in text to variable
                  Dval = chrdpr(lflen, ZMntx1(i, FLin(1)))
               ELSE
                  !                 current value is 'none', set to -999.
                  Dval = nodat
               END IF
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qrespd


SUBROUTINE qrespo(Messfl, Sclu, Sgrp, Opcnt, Oplen, Mxsel, Mnsel, Opval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Opcnt
   INTEGER :: Oplen
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, DIMENSION(Opcnt) :: Mxsel
   INTEGER, DIMENSION(Opcnt) :: Mnsel
   INTEGER, DIMENSION(Oplen) :: Opval
   !
   ! Local variable declarations
   !
   INTEGER :: i, iret, retcod, sglchr
   EXTERNAL qgetop, qsetop, wmsgtp, zedt0m
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Perform option type field only data screen.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster number on message file
   !  SGRP   - group number on message file
   !  OPCNT  - number of sets of options on screen
   !  OPLEN  - total number of options which may be selected from screen
   !  MXSEL  - maximum number of options which may be selected per set
   !  MNSEL  - minimum number of options which may be selected per set
   !  OPVAL  - array of order numbers, within sets, of selected fields

   !  + + + LOCAL VARIABLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   Loop_1_1: DO

      !     get needed info from WDM file
      CALL wmsgtp(Messfl, Sclu, Sgrp, i, retcod)
      CALL qsetop(Opcnt, Oplen, Mxsel, Mnsel, Opval)
      !     do 1-d data screen editing
      CALL zedt0m(sglchr, iret)
      !     go back on oops
      IF (iret/=-1) THEN

         CALL qgetop(Oplen, Opval)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qrespo
