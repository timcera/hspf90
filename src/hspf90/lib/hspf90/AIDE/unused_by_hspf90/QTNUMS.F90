!

SUBROUTINE qspuia(Messfl, Sclu, Sgrp, Imin, Imax, Idef, Nsiz, Ichk, Nval, Ivals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, DIMENSION(1) :: Imin
   INTEGER, DIMENSION(1) :: Imax
   INTEGER, DIMENSION(1) :: Idef
   INTEGER :: Ichk
   INTEGER :: Nval
   INTEGER, DIMENSION(Nsiz) :: Ivals
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   REAL(KIND=REAL64), DIMENSION(1) :: ddum
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   REAL, DIMENSION(1) :: rdum
   EXTERNAL qrspia, qscset
   !
   ! End of declarations
   !

   !  Get a set of integer numbers from the user from the terminal.
   !  The min, max, and default values are set by the calling code.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  IMIN   - minimum acceptable value
   !  IMAX   - maximum acceptable value
   !  IDEF   - default value
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  IVALS  - array of the values

   !  + + + LOCAL VARAIBLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   idum(1) = 0
   idum1(1) = 1
   rdum(1) = 0.0
   ddum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, Imin, Imax, Idef, rdum, rdum, rdum, ddum, ddum, ddum, idum, &
         & idum, idum, idum1, blnk)

   CALL qrspia(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Ivals)

END SUBROUTINE qspuia


SUBROUTINE qrspia(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Ivals)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(IN) :: Ichk
   INTEGER, INTENT(INOUT) :: Nval
   INTEGER, INTENT(INOUT), DIMENSION(Nsiz) :: Ivals
   !
   ! Local variable declarations
   !
   INTEGER :: cnt, donfg, i, i0, i1, intflg, inum, iret, irow, j, lsclu, lsgrp, nchk, nrow, &
         & prvflg, resp
   INTEGER, DIMENSION(3, 10) :: cval
   INTEGER, DIMENSION(2, 10) :: ival
   REAL, DIMENSION(10) :: rval
   CHARACTER(1), DIMENSION(80, 10) :: tbuff
   INTEGER, EXTERNAL :: zcmdon
   EXTERNAL pmxtxi, qrescn, qresp, zgtret, zipi, zmnsst, zstcma
   !
   ! End of declarations
   !

   !  Get a set of integer numbers from the user from the terminal.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  IVALS  - array of the values

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   lsclu = 1
   donfg = 0

   IF (Nval > 0) THEN
      !     exact number of values needed is provided
      nchk = Nval
   ELSE
      !     get any number, up to max allowed
      nchk = Nsiz
   END IF

   CALL zipi(Nsiz, i0, Ivals)

   inum = 2
   irow = 1
   Loop_1_3: DO
      !     loop until all values entered or user wants out
      !     allow previous and interrupt commands
      i = 4
      IF (zcmdon(i) == 0) THEN
         !        make 'prev' available
         j = 1
         CALL zstcma(i, j)
         prvflg = 0
      ELSE
         !        'Prev' already available, set flag to not turn it off
         prvflg = 1
      END IF
      i = 16
      IF (zcmdon(i) == 0) THEN
         !        make 'Intrpt' available
         j = 1
         CALL zstcma(i, j)
         intflg = 0
      ELSE
         !        'Intrpt' already available, set flag to not turn it off
         intflg = 1
      END IF
      IF (irow + 9 <= nchk) THEN
         !        room for 10 more rows of values
         nrow = 10
      ELSE
         !        running into end of allowed data
         nrow = nchk - irow + 1
      END IF
      DO i = 1, nrow
         ival(1, i) = irow + i - 1
         ival(2, i) = Ivals(irow + i - 1)
      END DO

      CALL qrescn(Messfl, Sclu, Sgrp, inum, i1, i1, nrow, i1, ival, rval, cval, tbuff)
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !        user wants Next screen
         IF (irow + nrow - 1 == nchk) THEN
            !           at end of data, clean exit
            i = 0
            Loop_2_1: DO
               !              accept any valid values from last screen
               i = i + 1
               !               good enough
               IF (ival(2, i) > -999) Ivals(irow + i - 1) = ival(2, i)
               IF (i >= nrow .OR. ival(2, i) <= -999) THEN
                  IF (i == nrow .AND. ival(2, nrow) > -999) THEN
                     !                    all values on screen are good
                     cnt = irow + nrow - 1
                  ELSE
                     !                    only first I-1 values on screen are good
                     cnt = irow + i - 2
                  END IF
                  donfg = 1
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         ELSE
            !           do next set of values
            DO i = 1, nrow
               Ivals(irow + i - 1) = ival(2, i)
            END DO
            irow = irow + 10
         END IF
      ELSE IF (iret == 2) THEN
         !        user wants previous screen
         IF (irow <= 1) THEN
            !           user backing out of input
            donfg = 1
            cnt = 0
            !           room to back up
         ELSE IF (irow - nrow < 1) THEN
            !           dont back up past first row
            irow = 1
         ELSE
            !           back up NROW rows
            irow = irow - nrow
         END IF
      ELSE IF (iret == 7) THEN
         !        user interrupting out of input
         donfg = 1
         i = 0
         Loop_2_2: DO
            !           accept any valid values from last screen
            i = i + 1
            !             good enough
            IF (ival(2, i) > -999) Ivals(irow + i - 1) = ival(2, i)
            IF (i >= nrow .OR. ival(2, i) <= -999) THEN
               IF (i == nrow .AND. ival(2, nrow) > -999) THEN
                  !                 all values on screen are good
                  cnt = irow + nrow - 1
               ELSE
                  !                 only first I-1 values on screen are good
                  cnt = irow + i - 2
               END IF
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END IF

      IF (donfg == 1) THEN
         !        exiting
         IF (prvflg == 0) THEN
            !           turn off previous command
            i = 4
            CALL zstcma(i, i0)
         END IF
         IF (intflg == 0) THEN
            !           turn off interrupt command
            i = 16
            CALL zstcma(i, i0)
         END IF
         IF ((cnt > 0 .OR. iret == 1) .AND. Ichk == 1) THEN
            !           check number of values
            IF (Nval > 0) THEN
               !              check number input against number desired
               lsgrp = 78
               i = 2
               ival(1, 1) = cnt
               ival(2, 1) = Nval
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i, ival)
            ELSE
               !              just show total valid values entered
               lsgrp = 79
               ival(1, 1) = cnt
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i1, ival)
            END IF
            CALL zmnsst
            lsgrp = 83
            CALL qresp(Messfl, lsclu, lsgrp, resp)
            !             dont exit just yet
            IF (resp == 2) donfg = 0
         END IF
      END IF
      IF (donfg/=0) THEN

         Nval = cnt
         EXIT Loop_1_3
      END IF
   END DO Loop_1_3

END SUBROUTINE qrspia


SUBROUTINE qspura(Messfl, Sclu, Sgrp, Rmin, Rmax, Rdef, Nsiz, Ichk, Nval, Rvals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL, DIMENSION(1) :: Rmin
   REAL, DIMENSION(1) :: Rmax
   REAL, DIMENSION(1) :: Rdef
   INTEGER :: Ichk
   INTEGER :: Nval
   REAL, DIMENSION(Nsiz) :: Rvals
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   REAL(KIND=REAL64), DIMENSION(1) :: ddum
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   EXTERNAL qrspra, qscset
   !
   ! End of declarations
   !

   !  Get a set of real numbers from the user from the terminal.
   !  The min, max, and default values are set by the calling code.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  RMIN   - minimum acceptable value
   !  RMAX   - maximum acceptable value
   !  RDEF   - default value
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  RVALS  - array of the values

   !  + + + LOCAL VARAIBLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   idum1(1) = 1
   idum(1) = 0
   ddum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, idum, idum, idum, Rmin, Rmax, Rdef, ddum, ddum, ddum, idum, &
         & idum, idum, idum1, blnk)

   CALL qrspra(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Rvals)

END SUBROUTINE qspura


SUBROUTINE qrspra(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Rvals)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(IN) :: Ichk
   INTEGER, INTENT(INOUT) :: Nval
   REAL, INTENT(INOUT), DIMENSION(Nsiz) :: Rvals
   !
   ! Local variable declarations
   !
   INTEGER :: cnt, donfg, i, i0, i1, intflg, iret, irow, j, lsclu, lsgrp, nchk, nrow, prvflg, resp
   INTEGER, DIMENSION(3, 10) :: cval
   INTEGER, DIMENSION(10) :: ival
   REAL :: r0
   REAL, DIMENSION(10) :: rval
   CHARACTER(1), DIMENSION(80, 10) :: tbuff
   INTEGER, EXTERNAL :: zcmdon
   EXTERNAL pmxtxi, qrescn, qresp, zgtret, zipr, zmnsst, zstcma
   !
   ! End of declarations
   !

   !  Get a set of real numbers from the user from the terminal.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  RVALS  - array of the values

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   r0 = 0.0
   lsclu = 1
   donfg = 0

   IF (Nval > 0) THEN
      !     exact number of values needed is provided
      nchk = Nval
   ELSE
      !     get any number, up to max allowed
      nchk = Nsiz
   END IF

   CALL zipr(Nsiz, r0, Rvals)

   irow = 1
   Loop_1_3: DO
      !     loop until all values entered or user wants out
      !     allow previous and interrupt commands
      i = 4
      IF (zcmdon(i) == 0) THEN
         !        make 'prev' available
         j = 1
         CALL zstcma(i, j)
         prvflg = 0
      ELSE
         !        'Prev' already available, set flag to not turn it off
         prvflg = 1
      END IF
      i = 16
      IF (zcmdon(i) == 0) THEN
         !        make 'Intrpt' available
         j = 1
         CALL zstcma(i, j)
         intflg = 0
      ELSE
         !        'Intrpt' already available, set flag to not turn it off
         intflg = 1
      END IF
      IF (irow + 9 <= nchk) THEN
         !        room for 10 more rows of values
         nrow = 10
      ELSE
         !        running into end of allowed data
         nrow = nchk - irow + 1
      END IF
      DO i = 1, nrow
         ival(i) = irow + i - 1
         rval(i) = Rvals(irow + i - 1)
      END DO

      CALL qrescn(Messfl, Sclu, Sgrp, i1, i1, i1, nrow, i1, ival, rval, cval, tbuff)
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !        user wants Next screen
         IF (irow + nrow - 1 == nchk) THEN
            !           at end of data, clean exit
            i = 0
            Loop_2_1: DO
               !              accept any valid values from last screen
               i = i + 1
               !               good enough
               IF (rval(i) > -999.0) Rvals(irow + i - 1) = rval(i)
               IF (i >= nrow .OR. rval(i) <= -999.0) THEN
                  IF (i == nrow .AND. rval(nrow) > -999.0) THEN
                     !                    all values on screen are good
                     cnt = irow + nrow - 1
                  ELSE
                     !                    only first I-1 values on screen are good
                     cnt = irow + i - 2
                  END IF
                  donfg = 1
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         ELSE
            !           do next set of values
            DO i = 1, nrow
               Rvals(irow + i - 1) = rval(i)
            END DO
            irow = irow + 10
         END IF
      ELSE IF (iret == 2) THEN
         !        user wants previous screen
         IF (irow <= 1) THEN
            !           user backing out of input
            donfg = 1
            cnt = 0
            !           room to back up
         ELSE IF (irow - nrow < 1) THEN
            !           dont back up past first row
            irow = 1
         ELSE
            !           back up NROW rows
            irow = irow - nrow
         END IF
      ELSE IF (iret == 7) THEN
         !        user interrupting out of input
         donfg = 1
         i = 0
         Loop_2_2: DO
            !           accept any valid values from last screen
            i = i + 1
            !             good enough
            IF (rval(i) > -999.0) Rvals(irow + i - 1) = rval(i)
            IF (i >= nrow .OR. rval(i) <= -999.0) THEN
               IF (i == nrow .AND. rval(nrow) > -999.0) THEN
                  !                 all values on screen are good
                  cnt = irow + nrow - 1
               ELSE
                  !                 only first I-1 values on screen are good
                  cnt = irow + i - 2
               END IF
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END IF

      IF (donfg == 1) THEN
         !        exiting
         IF (prvflg == 0) THEN
            !           turn off previous
            i = 4
            CALL zstcma(i, i0)
         END IF
         IF (intflg == 0) THEN
            !           turn off interrupt
            i = 16
            CALL zstcma(i, i0)
         END IF
         IF ((cnt > 0 .OR. iret == 1) .AND. Ichk == 1) THEN
            !           check number of values
            IF (Nval > 0) THEN
               !              check number input against number desired
               lsgrp = 78
               i = 2
               ival(1) = cnt
               ival(2) = Nval
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i, ival)
            ELSE
               !              just show total valid values entered
               lsgrp = 79
               ival(1) = cnt
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i1, ival)
            END IF
            CALL zmnsst
            lsgrp = 83
            CALL qresp(Messfl, lsclu, lsgrp, resp)
            !             dont exit just yet
            IF (resp == 2) donfg = 0
         END IF
      END IF
      IF (donfg/=0) THEN

         Nval = cnt
         EXIT Loop_1_3
      END IF
   END DO Loop_1_3

END SUBROUTINE qrspra


SUBROUTINE qspuda(Messfl, Sclu, Sgrp, Dmin, Dmax, Ddef, Nsiz, Ichk, Nval, Dvals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   REAL(KIND=REAL64), DIMENSION(1) :: Dmin
   REAL(KIND=REAL64), DIMENSION(1) :: Dmax
   REAL(KIND=REAL64), DIMENSION(1) :: Ddef
   INTEGER :: Ichk
   INTEGER :: Nval
   REAL(KIND=REAL64), DIMENSION(Nsiz) :: Dvals
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(1) :: blnk
   INTEGER :: i1
   INTEGER, DIMENSION(1) :: idum, idum1
   REAL, DIMENSION(1) :: rdum
   EXTERNAL qrspda, qscset
   !
   ! End of declarations
   !

   !  Get a set of real numbers from the user from the terminal.
   !  The min, max, and default values are set by the calling code.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  DMIN   - minimum acceptable value
   !  DMAX   - maximum acceptable value
   !  DDEF   - default value
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  DVALS  - array of the values

   !  + + + LOCAL VARAIBLES + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   idum1(1) = 1
   idum(1) = 0
   rdum(1) = 0.0
   blnk(1) = " "

   !  set min/max/def to user defined values
   CALL qscset(i1, i1, i1, i1, i1, idum, idum, idum, rdum, rdum, rdum, Dmin, Dmax, Ddef, idum, &
         & idum, idum, idum1, blnk)

   CALL qrspda(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Dvals)

END SUBROUTINE qspuda


SUBROUTINE qrspda(Messfl, Sclu, Sgrp, Nsiz, Ichk, Nval, Dvals)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Nsiz
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(IN) :: Ichk
   INTEGER, INTENT(INOUT) :: Nval
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Nsiz) :: Dvals
   !
   ! Local variable declarations
   !
   INTEGER :: cnt, donfg, i, i0, i1, intflg, iret, irow, j, lsclu, lsgrp, nchk, nrow, prvflg, resp
   INTEGER, DIMENSION(3, 10) :: cval
   REAL(KIND=REAL64) :: d0
   REAL(KIND=REAL64), DIMENSION(10) :: dval
   INTEGER, DIMENSION(10) :: ival
   REAL, DIMENSION(10) :: rval
   CHARACTER(1), DIMENSION(80, 10) :: tbuff
   INTEGER, EXTERNAL :: zcmdon
   EXTERNAL pmxtxi, qrescd, qresp, zgtret, zipd, zmnsst, zstcma
   !
   ! End of declarations
   !

   !  Get a set of real numbers from the user from the terminal.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of ANNIE message file
   !  SCLU   - cluster number in the message file
   !  SGRP   - group number in cluster
   !  NSIZ   - size of buffer
   !  ICHK   - flag indicating whether or not to check number of input values
   !  0 - dont check, 1 - check, get user to confirm
   !  NVAL   - number of values to get, if -999 then count entries
   !  DVALS  - array of the values

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   d0 = 0.0
   lsclu = 1
   donfg = 0

   IF (Nval > 0) THEN
      !     exact number of values needed is provided
      nchk = Nval
   ELSE
      !     get any number, up to max allowed
      nchk = Nsiz
   END IF

   CALL zipd(Nsiz, d0, Dvals)

   irow = 1
   Loop_1_3: DO
      !     loop until all values entered or user wants out
      !     allow previous and interrupt commands
      i = 4
      IF (zcmdon(i) == 0) THEN
         !        make 'prev' available
         j = 1
         CALL zstcma(i, j)
         prvflg = 0
      ELSE
         !        'Prev' already available, set flag to not turn it off
         prvflg = 1
      END IF
      i = 16
      IF (zcmdon(i) == 0) THEN
         !        make 'Intrpt' available
         j = 1
         CALL zstcma(i, j)
         intflg = 0
      ELSE
         !        'Intrpt' already available, set flag to not turn it off
         intflg = 1
      END IF
      IF (irow + 9 <= nchk) THEN
         !        room for 10 more rows of values
         nrow = 10
      ELSE
         !        running into end of allowed data
         nrow = nchk - irow + 1
      END IF
      DO i = 1, nrow
         ival(i) = irow + i - 1
         dval(i) = Dvals(irow + i - 1)
      END DO

      CALL qrescd(Messfl, Sclu, Sgrp, i1, i1, i1, i1, nrow, i1, ival, rval, dval, cval, tbuff)
      CALL zgtret(iret)
      IF (iret == 1) THEN
         !        user wants Next screen
         IF (irow + nrow - 1 == nchk) THEN
            !           at end of data, clean exit
            i = 0
            Loop_2_1: DO
               !              accept any valid values from last screen
               i = i + 1
               !               good enough
               IF (dval(i) > -999.0) Dvals(irow + i - 1) = dval(i)
               IF (i >= nrow .OR. dval(i) <= -999.0) THEN
                  IF (i == nrow .AND. dval(nrow) > -999.0) THEN
                     !                    all values on screen are good
                     cnt = irow + nrow - 1
                  ELSE
                     !                    only first I-1 values on screen are good
                     cnt = irow + i - 2
                  END IF
                  donfg = 1
                  EXIT Loop_2_1
               END IF
            END DO Loop_2_1
         ELSE
            !           do next set of values
            DO i = 1, nrow
               Dvals(irow + i - 1) = dval(i)
            END DO
            irow = irow + 10
         END IF
      ELSE IF (iret == 2) THEN
         !        user wants previous screen
         IF (irow <= 1) THEN
            !           user backing out of input
            donfg = 1
            cnt = 0
            !           room to back up
         ELSE IF (irow - nrow < 1) THEN
            !           dont back up past first row
            irow = 1
         ELSE
            !           back up NROW rows
            irow = irow - nrow
         END IF
      ELSE IF (iret == 7) THEN
         !        user interrupting out of input
         donfg = 1
         i = 0
         Loop_2_2: DO
            !           accept any valid values from last screen
            i = i + 1
            !             good enough
            IF (dval(i) > -999.0) Dvals(irow + i - 1) = dval(i)
            IF (i >= nrow .OR. dval(i) <= -999.0) THEN
               IF (i == nrow .AND. dval(nrow) > -999.0) THEN
                  !                 all values on screen are good
                  cnt = irow + nrow - 1
               ELSE
                  !                 only first I-1 values on screen are good
                  cnt = irow + i - 2
               END IF
               EXIT Loop_2_2
            END IF
         END DO Loop_2_2
      END IF

      IF (donfg == 1) THEN
         !        exiting
         IF (intflg == 0) THEN
            !           turn off previous
            i = 4
            CALL zstcma(i, i0)
         END IF
         IF (prvflg == 0) THEN
            !           turn off interrupt
            i = 16
            CALL zstcma(i, i0)
         END IF
         IF ((cnt > 0 .OR. iret == 1) .AND. Ichk == 1) THEN
            !           check number of values
            IF (Nval > 0) THEN
               !              check number input against number desired
               lsgrp = 78
               i = 2
               ival(1) = cnt
               ival(2) = Nval
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i, ival)
            ELSE
               !              just show total valid values entered
               lsgrp = 79
               ival(1) = cnt
               CALL pmxtxi(Messfl, lsclu, lsgrp, i1, i1, -i1, i1, ival)
            END IF
            CALL zmnsst
            lsgrp = 83
            CALL qresp(Messfl, lsclu, lsgrp, resp)
            !             dont exit just yet
            IF (resp == 2) donfg = 0
         END IF
      END IF
      IF (donfg/=0) THEN

         Nval = cnt
         EXIT Loop_1_3
      END IF
   END DO Loop_1_3

END SUBROUTINE qrspda
