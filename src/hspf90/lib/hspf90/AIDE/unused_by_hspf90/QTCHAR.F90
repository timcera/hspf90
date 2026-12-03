! SUBROUTINE qrspin was moved from '../QTCHAR.F90'
SUBROUTINE qrspin(Inans, Ilans, Ctans)
   USE hspf_response_state, ONLY: &
         nans, &
         lans, &
         rsinit, &
         tans
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to set responses in common for QRESP (menu) type question

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inans
   INTEGER, INTENT(IN) :: Ilans
   CHARACTER(1), DIMENSION(Ilans, Inans), INTENT(IN) :: Ctans

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INANS - number of valid responses
   !  ILANS - length of valid responses
   !  CTANS - buffer of valid responses

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: len, pos, tlans

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  full length of valid responses
   tlans = Inans * Ilans

   !  fill in common block values
   NAns = Inans
   LAns = Ilans
   CALL chrchr(tlans, Ctans, TAns)
   !  turn on init responses flag
   RSinit = 1

   !  blank out unused portion of common buffer (TANS)
   len = 480 - tlans
   pos = tlans + 1
   IF (len > 0) CALL zipc(len, blnk, TAns(pos))

END SUBROUTINE qrspin


! SUBROUTINE chkans was moved from '../QTCHAR.F90'
SUBROUTINE chkans(Ulen, Str, Blnk, Umesfl, Gptr, Hptr, Resp)
   USE hspf_response_state, ONLY: &
         nans, &
         lans, &
         tans, &
         obuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine checks character answers supplied by the user.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ulen
   CHARACTER(1), DIMENSION(Ulen), INTENT(INOUT) :: Str
   CHARACTER(1), INTENT(IN) :: Blnk
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Gptr
   INTEGER, DIMENSION(*), INTENT(IN) :: Hptr
   INTEGER, INTENT(OUT) :: Resp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  ULEN   - length of users response
   !  UMESFL - message file containing question
   !  GPTR   - pointer to general help info
   !  HPTR   - array of pointers to specific option help
   !  BLNK   - character blank
   !  STR    - users response string
   !  RESP   - number of users response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: help

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cresp, i, i80, ians, j, k, lsclu, lsgrp, tlen, tresp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA help/"?"/

   !  + + + EXTERNALS + + +
   EXTERNAL chkanq, chrchr, prntxt, prtans, zipc

   !  + + + LOCAL VARIALBLES + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i80 = 80
   Resp = 0
   lsclu = 1

   tlen = LAns * NAns
   CALL chkanq(NAns, LAns, Ulen, tlen, TAns, Str, tresp, cresp)

   IF (cresp/=0) THEN
      !     print conflicting response message
      CALL zipc(i80, Blnk, OBuff)
      !     fill the output buffer with the confliction values
      ians = (tresp - 1) * LAns + 1
      CALL chrchr(LAns, TAns(ians), OBuff)

      k = lenstr(LAns, OBuff) + 1
      OBuff(k) = ","
      k = k + 2
      ians = (cresp - 1) * LAns + 1
      CALL chrchr(LAns, TAns(ians), OBuff(k))

      lsgrp = 5
      CALL prntxt(MESSFL, lsclu, lsgrp)
      !     CALL PRTSCR(I80,OBUFF)
   ELSE IF (tresp <= 0) THEN
      !     no valid response entered
      IF (Str(1) == help) THEN
         !        user needs help
         i = -1
         !           show general help
         IF (Gptr/=0) CALL prntxt(Umesfl, i, Gptr)
         DO j = 1, NAns
            !           show specific help if it exists
            IF (Hptr(j)/=0) CALL prntxt(Umesfl, i, Hptr(j))
         END DO
         !        print a list of valid responses.
         lsgrp = 4
         CALL prntxt(MESSFL, lsclu, lsgrp)
         !        print the valid values
         i = LAns * NAns
         CALL prtans(Blnk, i, LAns, NAns, TAns, OBuff, j)
      ELSE
         !        print bad response message.
         lsgrp = 6
         CALL prntxt(MESSFL, lsclu, lsgrp)
      END IF
   ELSE
      !     good response
      Resp = tresp
   END IF

END SUBROUTINE chkans
