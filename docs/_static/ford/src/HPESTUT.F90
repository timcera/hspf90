SUBROUTINE setpst(Messu, Msgfl, Supfil, Outlev, Ecount)
   USE hspf_pest_state, ONLY: maxnum, &
         maxvec, &
         used, &
         num, &
         id, &
         supvar
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read (and echo) pest supplemental file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Supfil
   INTEGER, INTENT(INOUT) :: Outlev
   INTEGER, INTENT(IN) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit to write messages on
   !     MSGFL  - unit cotaining text for error messages
   !     SUPFIL - unit number of pest supplemental file
   !     OUTLEV - run interpreter output level
   !     ECOUNT - count of errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, iecnt, j, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     cluster for messages
   sclu = 241
   !     start processing message
   sgrp = 1
   CALL pmxtft(Msgfl, Messu, sclu, sgrp)

   !     save original error count
   iecnt = Ecount

   !     initialize common block
   DO i = 1, MAXVEC
      DO j = 1, MAXNUM
         SUpvar(j, i) = -1.0E37
      END DO
   END DO

   USed = 0
   !     loop thru supplemental file
   100 USed = USed + 1
   IF (USed > MAXVEC) THEN
      !         too many arrays, increase maxvec
      CALL omsti(MAXVEC)
      sgrp = 11
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   ELSE
      READ(Supfil, *, ERR=150, END=400) ID(USed), NUm(USed)
      GOTO 200
      !           error reading header
      150 CALL omsti(USed)
      CALL omsti(ID(USed))
      CALL omsti(NUm(USed))
      sgrp = 12
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      200 IF (ID(USed) == 0) THEN
         !           skip this supplemental record
         USed = USed - 1
         IF (Outlev > 8) THEN
            WRITE(Messu, 99004)
            99004 FORMAT("   Skip supplemental record")
         END IF
      ELSE
         IF (Outlev > 6) THEN
            WRITE(Messu, 99001) ID(USed), USed, NUm(USed)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT("   Begin processing supplemental ID", i5, " into position", i5, &
                  " with ", i5, &
                  " values")
         END IF
         IF (NUm(USed) > MAXNUM) THEN
            !             too many entries in array
            CALL omsti(USed)
            CALL omsti(ID(USed))
            CALL omsti(MAXNUM)
            CALL omsti(NUm(USed))
            sgrp = 13
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         ELSE
            !             check to see if array identifier has already been used
            DO j = 1, USed - 1
               IF (ID(j) == ID(USed)) THEN
                  !                 already in use
                  CALL omsti(ID(USed))
                  CALL omsti(USed)
                  CALL omsti(j)
                  sgrp = 14
                  CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               END IF
            END DO
            !             read current values
            READ(Supfil, *, ERR=210, END=400)(SUpvar(i, USed), i = 1, NUm(USed))
            IF (Outlev > 7) THEN
               WRITE(Messu, 99002)(SUpvar(i, USed), i = 1, NUm(USed))
               99002 FORMAT("     Supplemental values:", (10X, 5(1X, 1G14.6)))
            END IF
            GOTO 300
            !               error reading supplemental values
            210 CALL omsti(ID(USed))
            CALL omsti(USed)
            CALL omsti(NUm(USed))
            sgrp = 15
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END IF
   END IF
   !       loop back up if no errors
   !       TODO: try to trap more errors in supp file
   300 IF (iecnt == Ecount) GOTO 100

   !     get here on end of supp file or too many errors
   400 USed = USed - 1
   IF (Outlev > 7) THEN
      WRITE(Messu, 99005) USed
      99005 FORMAT("   End of file on supplemental file after ", i5, " IDs")
   END IF

   IF (SUpvar(NUm(USed), USed) < -0.9E37) THEN
      !       error reading data from array, can this ever happen?
      CALL omsti(ID(USed))
      CALL omsti(USed)
      CALL omsti(NUm(USed))
      sgrp = 16
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
   END IF

   IF (Outlev > 2) THEN
      !       echo processed supplemental file contents
      WRITE(Messu, 99003) USed
      99003 FORMAT("   Processed ", i5, " supplemental IDs")
   END IF

   !     finished processing message
   sgrp = 2
   CALL pmxtft(Msgfl, Messu, sclu, sgrp)

END SUBROUTINE setpst


SUBROUTINE getvec(Messu, Msgfl, Nvals, Ipos, Outlev, Inbuff, Rval, Ecount, Valset)
   USE hspf_pest_state, ONLY: used, &
         num, &
         id, &
         supvar
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Update information in uci with values from PEST supplemental file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Messu
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(INOUT) :: Nvals
   INTEGER, INTENT(IN) :: Ipos
   INTEGER, INTENT(INOUT) :: Outlev
   CHARACTER(80), INTENT(OUT) :: Inbuff
   REAL, INTENT(OUT), DIMENSION(Nvals) :: Rval
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(OUT) :: Valset

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit to write messages on
   !     MSGFL  - unit cotaining text for error messages
   !     NVALS  - number of values in table
   !     IPOS   - position of last existing value in table
   !     OUTLEV - run interpreter output level
   !     INBUFF - record from uci file, pest ~X~ is removed in this routine
   !     RVAL   - values from uci file
   !     ECOUNT - count of errors
   !     VALSET - flag indicating whether values set from this routine

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: err, i, iind, ivec, sclu, sgrp, t1, t2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     no errors yet
   err = 0

   !     cluster for messages
   sclu = 241

   t1 = index(Inbuff, "~") + 1
   IF (t1 > 1) THEN
      !       this should be a record to update with pest parms
      t2 = index(Inbuff, "~", .TRUE.) - 1
      IF (t1 <= t2) THEN
         !         get the id for the pest supplemental info
         READ(Inbuff(t1:t2), *, ERR=20) ivec
         IF (Outlev > 4) THEN
            !           echo
            WRITE(Messu, 99003) ivec
            99003 FORMAT("   Begin processing supplemental ID", i5, " from UCI")
            IF (Outlev > 8) THEN
               !             what are we looking thru
               WRITE(Messu, 99004) USed
               99004 FORMAT("     Look thru", i5, " available update IDs")
            END IF
         END IF
         Loop_1_1: DO i = 1, USed
            IF (ID(i) == ivec) THEN
               !             found the values we want
               iind = i
               IF (Outlev > 8) THEN
                  WRITE(Messu, 99005) iind, ivec
                  99005 FORMAT("     Found ID match at position", i5, " ID", i5)
               END IF
               EXIT Loop_1_1
            ELSE IF (i == USed) THEN
               !             no match for id
               CALL omsti(ivec)
               sgrp = 21
               CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
               err = 1
            END IF
         END DO Loop_1_1
         GOTO 50
         !           error reading id
         20 CALL omsti(t1)
         CALL omsti(t2)
         sgrp = 22
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         err = 1
      ELSE
         !         problem with pest info flag delimeters
         CALL omsti(t1 - 1)
         CALL omsti(t2 + 1)
         sgrp = 23
         CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         err = 1
      END IF

      50 IF (err == 0) THEN
         IF (Outlev > 8) THEN
            !           about to update uci record text
            WRITE(Messu, 99006) t1 - 1, t2 + 1
            99006 FORMAT("     Update UCI record text to blank between", i5, " and", i5)
         END IF
         Inbuff(t1 - 1:t2 + 1) = " "

         IF (Outlev > 6) THEN
            !           about to replace message
            WRITE(Messu, 99007) NUm(iind), Ipos + 1, Nvals
            99007 FORMAT("     About to update", i5, " values beginning at", i5, &
                  " internal array size is", i5)
         END IF

         IF (Nvals/=NUm(iind) + Ipos - 1) THEN
            !           TODO: warning that counts dont match (might not be an error)
         END IF

         DO i = Ipos + 1, Ipos + NUm(iind)
            Rval(i) = SUpvar(i, iind)
         END DO

         IF (Outlev > 5) THEN
            !           echo new values
            WRITE(Messu, 99001) ID(iind)

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT("     Supplemental values from ID ", i5, &
                  " have replaced values in UCI.")
            WRITE(Messu, 99002)(Rval(i), i = Ipos + 1, Ipos + NUm(iind))
            99002 FORMAT(10X, 5(1X, 1G14.6))
         END IF
         !         updates made flag
         Valset = 1
      ELSE
         !         no pest updates to this record due to errors
         Valset = 0
      END IF
   ELSE
      !       no pest updates for this record
      Valset = 0
   END IF

END SUBROUTINE getvec
