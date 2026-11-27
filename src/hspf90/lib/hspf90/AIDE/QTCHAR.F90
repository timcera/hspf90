!     qtchar.f 2.1 9/4/91

SUBROUTINE gettxt(Umesfl, Sclu, Sgrp, Olen, Obuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  reads text from the message file into a buffer.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(INOUT) :: Olen
   CHARACTER(1), DIMENSION(Olen), INTENT(OUT) :: Obuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing string to read
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  OLEN   - length of string read from message file
   !  OBUFF  - string read from message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: i, initfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsgtt, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "
   initfg = 1
   !  init output buffer
   CALL zipc(Olen, blnk, Obuff)
   !  get the string from the message file
   CALL wmsgtt(Umesfl, Sclu, Sgrp, initfg, Olen, Obuff, i)

END SUBROUTINE gettxt


SUBROUTINE qtstr(Umesfl, Sclu, Sgrp, Len, Str)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine, after prompting the user, reads text from the
   !  terminal into the buffer.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), DIMENSION(Len), INTENT(INOUT) :: Str

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number for WDM file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  LEN    - length of string to read
   !  STR    - string containing users response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, iret, j, retcod, sglchr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wmsgtp, zedt0m, zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   Loop_1_1: DO

      !     get needed info from WDM file
      CALL wmsgtp(Umesfl, Sclu, Sgrp, i, retcod)
      !     put current value of string in menu text
      i = SCol(1)
      CALL chrchr(Len, Str, ZMntx1(i, FLin(1)))
      CALL zedt0m(sglchr, iret)
      !     do again on 'Oops'
      IF (iret/=-1) THEN
         !        put value from menu text into STR
         i = SCol(1)
         j = SCol(1) + FLen(1) - 1
         CALL zljust(ZMntxt(FLin(1))(i:j))
         CALL chrchr(Len, ZMntx1(i, FLin(1)), Str)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE qtstr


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


SUBROUTINE qresp(Umesfl, Sclu, Sgrp, Resp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses in the message file are used to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are specific
   !  character strings.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(INOUT) :: Resp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing question
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  RESP   - number of users response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: dpos, drec, id, iparm, ix, just, lresp, strlen
   CHARACTER(1), DIMENSION(63) :: str

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +
   !  (none)

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qresps, wdnxdv, wmsidp, wmsmns, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "
   !  find position of integer parameters id
   id = 2
   CALL wmsidp(Umesfl, Sclu, Sgrp, id, drec, dpos)
   !  get integer parm word from wdm (next data value)
   CALL wdnxdv(Umesfl, drec, dpos, iparm)
   !  get length of string and def response from integer parm word
   CALL wmsmns(iparm, lresp, strlen, ix, ix, ix)
   !       no current value, use default
   IF (Resp <= 0 .OR. Resp > 100) Resp = lresp

   CALL zipc(strlen, blnk, str)
   !  get response
   just = 1
   CALL qresps(Umesfl, Sclu, Sgrp, strlen, just, str, Resp)

END SUBROUTINE qresp


SUBROUTINE qresps(Umesfl, Sclu, Sgrp, Strlen, Just, Str, Strnum)
   USE hspf_response_state, ONLY: &
         nans, &
         lans, &
         dans, &
         tans
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts the user for a response with a question from
   !  the message file.  Valid responses in the message file are used to
   !  check the response.  The user is prompted until an acceptable
   !  answer is received.  The responses for this routine are specific
   !  character strings.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Strlen
   INTEGER, INTENT(IN) :: Just
   CHARACTER(1), DIMENSION(Strlen), INTENT(INOUT) :: Str
   INTEGER, INTENT(INOUT) :: Strnum

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - message file containing question
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  STRLEN - length of string response
   !  JUST   - justification of string (0-right, 1-left)
   !  STRNUM - number of users response
   !  STR    - users response string

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(63) :: anstr
   INTEGER :: clen, i, len, numb, retcod, strpos, width

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wmsgtm, zslmnn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  get parameters from WDM file
   CALL wmsgtm(MESSFL, Sclu, Sgrp, numb, width, clen, retcod)
   IF (retcod/=0) WRITE(*, *) "WDM problems, RETCOD", retcod

   IF (lenstr(Strlen, Str) > 0) THEN
      !     default response string already set, determine resp number
      i = 480
      len = lenstr(i, TAns)
      strpos = strfnd(len, TAns, Strlen, Str)
      IF (strpos > 0) THEN
         !        default matches a valid response
         Strnum = strpos / LAns + 1
      ELSE
         !        no match found, set default to first response
         Strnum = 1
         CALL chrchr(LAns, TAns, Str)
      END IF
   ELSE IF (Strnum > 0 .AND. Strnum <= NAns) THEN
      !     use the integer value of the string for default
      i = LAns * (Strnum - 1) + 1
      CALL chrchr(LAns, TAns(i), Str)
   ELSE
      !     still no valid response, set to one
      Strnum = 1
   END IF
   DAns = Strnum

   CALL zslmnn(numb, width, clen, Strnum, anstr, retcod)
   IF (retcod == 1) THEN
      READ(anstr, 99001)(Str(i), i = 1, LAns)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(63A1)
   END IF

END SUBROUTINE qresps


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


SUBROUTINE chkanq(Nans, Lans, Ulen, Tlen, Tans, Str, Tresp, Cresp)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine checks character answers supplied by the user.
   !  It also returns the number of a conflicting answer if it exists.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nans
   INTEGER, INTENT(IN) :: Lans
   INTEGER, INTENT(IN) :: Ulen
   INTEGER, INTENT(IN) :: Tlen
   CHARACTER(1), INTENT(IN), DIMENSION(Tlen) :: Tans
   CHARACTER(1), DIMENSION(Ulen), INTENT(INOUT) :: Str
   INTEGER, INTENT(INOUT) :: Tresp
   INTEGER, INTENT(INOUT) :: Cresp

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NANS   - number of answers to question
   !  LANS   - length of answers to question
   !  ULEN   - length of users answer
   !  TLEN   - NANS*LANS
   !  TANS   - allowable answers string
   !  STR    - users answer string
   !  TRESP  - number of users answer
   !  CRESP  - number of conflict answer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ians, match

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +
   !  (none)

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL qupcas

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Tresp = 1
   match = 1

   !  convert users response to upper case for check
   CALL qupcas(Ulen, Str)
   Loop_1_2: DO

      ians = (Tresp - 1) * Lans + match
      IF (Str(match) == Tans(ians)) THEN
         match = match + 1
      ELSE
         Tresp = Tresp + 1
         match = 1
      END IF

      IF (Tresp > Nans) THEN
         !        didn't find answer - get out of loop.
         Tresp = 0
         match = Lans + 1
      END IF
      IF (match > Ulen) THEN

         !        check for conflicting response.
         Cresp = 0
         i = ians + 1
         IF (i <= Tlen) THEN
            IF (Ulen < Lans .AND. Tresp/=Nans .AND. Tans(i)/=blnk) THEN
               Cresp = Tresp + 1
               match = 1
               Loop_2_1: DO

                  ians = (Cresp - 1) * Lans + match
                  IF (Str(match) == Tans(ians)) THEN
                     match = match + 1
                  ELSE
                     Cresp = Cresp + 1
                     match = 1
                  END IF

                  IF (Cresp > Nans) THEN
                     !                    no conflicting response - get out
                     Cresp = 0
                     match = Lans + 1
                  END IF

                  IF (match > Ulen) EXIT Loop_2_1
               END DO Loop_2_1

            END IF
         END IF
         EXIT Loop_1_2
      END IF
   END DO Loop_1_2

END SUBROUTINE chkanq


SUBROUTINE prtans(Blnk, Tlen, Lans, Nans, Tans, Obuff, Lincnt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  prints the valid character responses for a particular question

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), INTENT(IN) :: Blnk
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Lans
   INTEGER, INTENT(IN) :: Nans
   CHARACTER(1), DIMENSION(Tlen), INTENT(IN) :: Tans
   CHARACTER(1), DIMENSION(80), INTENT(INOUT) :: Obuff
   INTEGER, INTENT(INOUT) :: Lincnt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  BLNK   - blank character
   !  TLEN   - total length of character responses(NANS*LANS)
   !  LANS   - length of answers to question
   !  NANS   - number of answers to question
   !  TANS   - values of allowable character responses
   !  OBUFF  - buffer used to print responses
   !  LINCNT - number of lines printed

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i80, ians, k

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   i80 = 80
   Lincnt = 0
   !  clear output buffer
   100 CALL zipc(i80, Blnk, Obuff)
   k = 2
   Loop_1_1: DO

      i = i + 1
      ians = (i - 1) * Lans + 1
      CALL chrchr(Lans, Tans(ians), Obuff(k))
      k = lenstr(k + Lans, Obuff) + 1
      IF (i < Nans) THEN
         Obuff(k) = ","
         k = k + 2
      END IF
      IF (k + Lans > 77 .OR. i >= Nans) THEN
         !        CALL PRTSCR (K,OBUFF)
         Lincnt = Lincnt + 1
         IF (i >= Nans) EXIT Loop_1_1
         GOTO 100
      END IF
   END DO Loop_1_1

END SUBROUTINE prtans
