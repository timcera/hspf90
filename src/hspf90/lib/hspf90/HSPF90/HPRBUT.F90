SUBROUTINE omsg(Messu, Messfl, Sclu, Sgrp, Count)
   USE hspf_message_output_state, ONLY: &
         icnt, &
         imsvl, &
         rcnt, &
         rmsvl, &
         datim, &
         cmsvl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     output an error or warning message

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(INOUT) :: Count

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - unit number to write message to
   !     MESSFL - unit number containing text of message
   !     SCLU   - cluster on message file containing message text
   !     SGRP   - group on message file containing message text
   !     COUNT  - count of messages written

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cont, cpos, decp, i0, i6, ilen, initfg, ipos, jlen, maxact, maxclu, maxcnt, maxgrp, &
         & olen, rlen, rpos, sdig, tpos
   CHARACTER(64) :: fname
   CHARACTER(1), DIMENSION(80) :: tbuf1
   CHARACTER(80) :: tbuff

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(tbuff, tbuf1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL decchx, hdmes3, intchr, omsini, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i6 = 6

   !     increment counter for this message
   Count = Count + 1

   IF (Count <= 50) THEN
      !       how many will we accept and what do we do when max is reached
      initfg = 1
      olen = 80
      CALL wmsgtt(Messfl, Sclu, Sgrp, initfg, olen, tbuf1, cont)
      initfg = 0
      READ(tbuff, 99001) maxcnt, maxgrp, maxact, ilen, rlen, sdig, decp

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(7I5)
      !         default
      IF (ilen == 0) ilen = 10
      !         default
      IF (rlen == 0) rlen = 10
      !         default
      IF (sdig == 0) sdig = 5
      !         default
      IF (decp == 0) decp = 2
   ELSE
      !       assume we dont want this again
      maxcnt = 1
   END IF

   IF (Count <= maxcnt) THEN
      !       write detailed error message
      WRITE(Messu, 99003)
      WRITE(Messu, 99003)
      !       first write line of asterisks as separator
      WRITE(Messu, 99002)
      WRITE(Messu, 99007)
      !       message id
      !       WRITE (MESSU,2040) SCLU,SGRP
      WRITE(tbuff, 99005) Sclu, Sgrp
      99005 FORMAT(" ERROR/WARNING ID:  ", 2I4)
      WRITE(Messu, 99004) tbuff
      CALL hdmes3(i6, tbuff)
      WRITE(Messu, 99007)
      !       initialize position in output arrays
      ipos = 0
      rpos = 0
      cpos = 0
      50 olen = 80
      CALL wmsgtt(Messfl, Sclu, Sgrp, initfg, olen, tbuf1, cont)
      IF (tbuff(1:2) == "&D") THEN
         !           include a date, use standard format
         WRITE(tbuff, 99006) DAtim
         99006 FORMAT(" DATE/TIME: ", i4, "/", i2, "/", i2, " ", i2, ":", i2)
      ELSE
         !           may include some user spec info
         tpos = 0
         60 tpos = tpos + 1
         IF (tbuff(tpos:tpos + 1) == "&I") THEN
            !               an integer
            ipos = ipos + 1
            !                 have an integer to write
            IF (ipos <= ICnt) CALL intchr(IMsvl(ipos), ilen, i0, jlen, tbuf1(tpos))
         ELSE IF (tbuff(tpos:tpos + 1) == "&R") THEN
            !               a real
            rpos = rpos + 1
            IF (rpos <= RCnt) THEN
               !                 have a real to write
               decp = -decp
               CALL decchx(RMsvl(rpos), rlen, sdig, decp, tbuf1(tpos))
            END IF
         ELSE IF (tbuff(tpos:tpos + 1) == "&C") THEN
            Loop_1_1: DO
               !               include some characters
               cpos = cpos + 1
               tbuf1(tpos) = CMsvl(cpos)
               tpos = tpos + 1
               !                 loop back with more characters
               IF (tbuf1(tpos)/="C" .OR. tpos >= 80) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
         IF (tpos < olen) GOTO 60
      END IF
      !         write the message
      WRITE(Messu, 99004) tbuff
      !         CALL HDMES3(I6,TBUFF)
      !         loop back if more text available
      IF (cont == 1) GOTO 50
      !       bottom separator
      WRITE(Messu, 99007)
      WRITE(Messu, 99002)
      WRITE(Messu, 99003)
   END IF

   IF (Count == maxcnt) THEN
      !       last time to print, write two lines of asterisks as separator
      WRITE(Messu, 99003)
      WRITE(Messu, 99003)
      WRITE(Messu, 99002)
      WRITE(Messu, 99002)
      WRITE(Messu, 99007)
      !       print last time message
      initfg = 1
      Loop_1_2: DO
         maxclu = 205
         olen = 80
         CALL wmsgtt(Messfl, maxclu, maxgrp, initfg, olen, tbuf1, cont)
         WRITE(Messu, 99004) tbuff
         !         CALL HDMES3(I6,TBUFF)
         initfg = 0
         !         loop back with more text
         IF (cont/=1) THEN
            !       write two lines of asterisks as separator to messu
            WRITE(Messu, 99007)
            WRITE(Messu, 99002)
            WRITE(Messu, 99002)
            IF (maxact == 1) THEN
               !         this is fatal!
               CALL hdmes3(i6, "Fatal HSPF Error")
               INQUIRE(UNIT = Messu, NAME=fname)
               tbuff = "  See file " // fname
               CALL hdmes3(i6, tbuff)
               STOP 1
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   !     reset storages
   CALL omsini

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(" **************************************************", &
         &"**********************************")
   99003 FORMAT(" ")
   99004 FORMAT(" * ", a80, " *")
   99007 FORMAT(" *", 82X, "*")

END SUBROUTINE omsg


SUBROUTINE omsini
   USE hspf_message_output_state, ONLY: &
         icnt, &
         rcnt, &
         datim, &
         ccnt
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     reset assoc parms to don't write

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

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ICnt = 0
   RCnt = 0
   CCnt = 0
   DO i = 1, 5
      DAtim(i) = 0
   END DO

END SUBROUTINE omsini


SUBROUTINE omsti(Ival)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   USE hspf_message_output_state, ONLY: &
         mxmsi, &
         icnt, &
         imsvl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     save an integer value to output with a hspf message

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER(KIND=INT32), INTENT(IN) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IVAL   - value to save

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     increment counter of values saved
   ICnt = ICnt + 1
   !       save value
   IF (ICnt <= MXMSI) IMsvl(ICnt) = Ival

END SUBROUTINE omsti


SUBROUTINE omstr(Rval)
   USE hspf_message_output_state, ONLY: &
         mxmsr, &
         rcnt, &
         rmsvl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     save an real value to output with a hspf message

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     RVAL   - value to save

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     increment counter of values saved
   RCnt = RCnt + 1
   !       save value
   IF (RCnt <= MXMSR) RMsvl(RCnt) = Rval

END SUBROUTINE omstr


SUBROUTINE omstc(Clen, Cval)
   USE hspf_message_output_state, ONLY: &
         mxmsc, &
         ccnt, &
         cmsvl
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     save character value to output with a hspf message

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Clen
   CHARACTER(1), INTENT(IN), DIMENSION(Clen) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CLEN   - length of character string
   !     CVAL   - character string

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

   DO i = 1, Clen
      !       increment counter of values saved
      CCnt = CCnt + 1
      !         save value
      IF (CCnt <= MXMSC) CMsvl(CCnt) = Cval(i)
   END DO

END SUBROUTINE omstc


SUBROUTINE omstd(Date)
   USE hspf_message_output_state, ONLY: &
         datim
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     save a date to output with a hspf message

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Date

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE   - date to save

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL exdate

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     save date in external format
   CALL exdate(Date, DAtim)

END SUBROUTINE omstd
