SUBROUTINE deluci(Ldrec)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! delete a UCI line and assoc info

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Ldrec

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LDREC  - record to delete, returned as previous record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tnxt, tpre

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! save some stuff
   tnxt = NXtrec(Ldrec)
   tpre = PRerec(Ldrec)

   ! get prev rec straight
   IF (tpre > 0) NXtrec(tpre) = tnxt
   ! get next rec straight
   IF (tnxt > 0) PRerec(tnxt) = tpre
   ! get the free rec straight
   PRerec(FRerec) = Ldrec
   ! get the deleted rec straight
   UCim(Ldrec) = " "
   UCindt(Ldrec) = 0
   NXtrec(Ldrec) = FRerec
   PRerec(Ldrec) = 0
   TYprec(Ldrec) = -3
   FRerec = Ldrec
   ! get previous record number
   Ldrec = tpre

END SUBROUTINE deluci


SUBROUTINE dmpkey
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! dump keyword info known about uci

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dpos, i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   ! + + + OUTPUT FORMATS + + +
   !2000  FORMAT (2X,A12,3I4,2I6)
   !2010  FORMAT (22X,I4,2I6)

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NUkwd
      dpos = UKwdfp(i)
      j = 1
      IF (UKwptn(dpos) > 0) THEN
         Loop_2_1: DO
            ! more to dump
            dpos = UKwptn(dpos)
            j = j + 1
            IF (UKwptn(dpos) <= 0) EXIT Loop_2_1
         END DO Loop_2_1
      END IF
   END DO

END SUBROUTINE dmpkey


SUBROUTINE dumper(Keyst, Keynd, Messu)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Dump a specified range of the user's control input to messu

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Keyst
   INTEGER, INTENT(IN) :: Keynd
   INTEGER, INTENT(INOUT) :: Messu

   !  + + + ARGUMENT DEFINITIONS + + +
   ! KEYST  - starting record numberending record number
   ! KEYND  - ending record number
   ! MESSU  - ftn unit no. to be used for printout of messages

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: im2, indent, key, sclu, sgrp
   CHARACTER(132) :: longbf
   CHARACTER(80) :: ucibf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getind, getuci, pmxtft

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   im2 = -2

   ! dumping message
   sclu = 210
   sgrp = 10
   CALL pmxtft(UMsgfl, Messu, sclu, sgrp)

   ! whiledo key<= keynd (force write of 1st record)
   key = -Keyst
   Loop_1_1: DO
      CALL getuci(im2, key, ucibf)
      CALL getind(key, indent)
      IF (indent <= 0) THEN
         ! no indent - write uci buffer as stored
         WRITE(Messu, 99001) ucibf
      ELSE
         ! add indent first
         longbf = " "
         WRITE(longbf(indent + 1:indent + 80), 99001) ucibf
         WRITE(Messu, 99002) longbf
         99002 FORMAT(5X, a132)
      END IF
      IF (key >= Keynd) EXIT Loop_1_1
   END DO Loop_1_1

   ! + + + OUTPUT FORMATS + + +
   99001 FORMAT(5X, a80)
   ! end whiledo

END SUBROUTINE dumper


SUBROUTINE getend(Cend)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! get the end keyword

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(4), INTENT(OUT) :: Cend

   !  + + + ARGUMENT DEFINITIONS + + +
   ! CEND    - end keyword

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Cend = UEnd

END SUBROUTINE getend


SUBROUTINE getknm(Ktyp, Krpt, Kname)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! get the next keyword associated with a type

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ktyp
   INTEGER, INTENT(IN) :: Krpt
   CHARACTER(12), INTENT(OUT) :: Kname

   !  + + + ARGUMENT DEFINITIONS + + +
   ! KTYP    - type of keyword
   ! KRPT    - repeat of keyword
   ! KNAME   - associated name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Kname = " "

   IF (NUkwd > 0) THEN
      ! keys to check
      i = 0
      j = 0
      Loop_1_1: DO
         i = i + 1
         IF (UKwdty(i) == Ktyp) THEN
            ! right type
            j = j + 1
            IF (j == Krpt) THEN
               Kname = UKwd(i)
               i = NUkwd
            END IF
         END IF
         IF (i >= NUkwd) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE getknm


SUBROUTINE getse(Itype, Irpt, Srec, Erec)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! find start and end position in a uci for a type of key

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Itype
   INTEGER, INTENT(IN) :: Irpt
   INTEGER, INTENT(OUT) :: Srec
   INTEGER, INTENT(OUT) :: Erec

   !  + + + ARGUMENT DEFINITIONS + + +
   ! ITYPE  - type of key - 1:RUN, 2:GLOBAL, 100:OPN, etc.
   ! IRPT   - which occurance of key
   ! SREC   - starting record
   ! EREC   - ending record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: found, i, icnt, ptr

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Srec = 0
   Erec = 0
   found = 0
   ptr = 0

   IF (NUkwd > 0) THEN
      ! keys to check
      icnt = 0
      i = 0
      Loop_1_1: DO
         i = i + 1
         IF (UKwdty(i) == Itype) THEN
            ! this is the correct type

            IF (Itype == 100) THEN
               ! operation-type keyword
               icnt = icnt + 1
               IF (Irpt == icnt) THEN
                  ! found correct repetition
                  found = 1
                  ! set pointer
                  ptr = UKwdfp(i)
               END IF
            ELSE
               ! other keyword type
               found = 1
               IF (Irpt <= UKwdct(i)) THEN
                  ! keyword occurs in file enough times

                  ! set pointer to first occurrence
                  ptr = UKwdfp(i)

                  IF (Irpt > 1) THEN
                     ! count through repeat occurrences as necessary
                     ! to get pointer to desired occurrence
                     DO icnt = 1, Irpt - 1
                        ptr = UKwptn(ptr)
                     END DO
                  END IF
               END IF
            END IF

            IF (ptr > 0) THEN
               ! get start and records using pointer
               Srec = UKwsrc(ptr)
               Erec = UKwerc(ptr)
            END IF
         END IF
         IF (i >= NUkwd .OR. found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

END SUBROUTINE getse


SUBROUTINE getuci(Ltyprc, Nrec, Ucibuf)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Retrieve a UCI line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ltyprc
   INTEGER, INTENT(INOUT) :: Nrec
   CHARACTER(80), INTENT(OUT) :: Ucibuf

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LTYPRC - type of record: -2:blank line,
   ! -1:comment,
   ! 0:unknown,
   ! >0:something useful
   ! NREC   - record number to start looking after and record found
   ! UCIBUF - UCI line

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: retcod

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getuciex

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL getuciex(Ltyprc, Nrec, Ucibuf, retcod)

END SUBROUTINE getuci


SUBROUTINE getuciex(Ltyprc, Nrec, Ucibuf, Retcod)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Retrieve a UCI line, and return type of record found

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ltyprc
   INTEGER, INTENT(INOUT) :: Nrec
   CHARACTER(80), INTENT(OUT) :: Ucibuf
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LTYPRC - type of record: -2:blank line,
   ! -1:comment,
   ! 0:unknown,
   ! >0:something useful
   ! NREC   - record number to start looking after and record found
   ! UCIBUF - UCI line
   ! RETCOD - type of record found

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: donfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   donfg = 0
   IF (Nrec > 0) THEN
      ! start with next record
      Nrec = NXtrec(Nrec)
   ELSE
      ! start with this record
      Nrec = -Nrec
   END IF

   IF (Nrec > 0) THEN
      Loop_1_1: DO
         ! something to look thru
         ! set next record
         IF (TYprec(Nrec) >= Ltyprc) THEN
            ! a match
            Ucibuf = UCim(Nrec)
            Retcod = TYprec(Nrec)
            donfg = 1
         ELSE
            ! not a match, look at next
            Nrec = NXtrec(Nrec)
         END IF
         IF (donfg/=0 .OR. Nrec <= 0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   IF (Nrec == 0) THEN
      ! didnt find record match
      Ucibuf = " "
      Retcod = 0
   END IF

END SUBROUTINE getuciex


SUBROUTINE getind(Nrec, Indent)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Retrieve the number of spaces to indent a UCI line.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nrec
   INTEGER, INTENT(OUT) :: Indent

   !  + + + ARGUMENT DEFINITIONS + + +
   ! NREC   - record number
   ! INDENT - number of spaces to indent line

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Nrec > 0) THEN
      ! valid record - return indent
      Indent = UCindt(Nrec)
   ELSE
      ! invalid record - no indent
      Indent = 0
   END IF

END SUBROUTINE getind


SUBROUTINE iniuci(Msgfl, Messu, Cend)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Initialize in memory uci buffer

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Messu
   CHARACTER(4), INTENT(OUT) :: Cend

   !  + + + ARGUMENT DEFINITIONS + + +
   ! MSGFL  - unit number of message file containing info needed
   ! MESSU  - unit number of output file
   ! CEND   - block delimiter string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(4) :: cend1
   INTEGER :: clen, i, sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL inikey, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! save unit numbers
   UMsgfl = Msgfl
   UMessu = Messu
   ! assume lots of output
   UOutlv = 10
   ! records in uci, dummy first rec
   NXtrec(1) = 0
   PRerec(1) = 0
   TYprec(1) = -2
   UCim(1) = " "
   UCindt(1) = 0
   ! the rest are free
   FRerec = 2
   DO i = 2, MXUCI
      NXtrec(i) = i + 1
      PRerec(i) = i - 1
      ! unknown
      TYprec(i) = -3
      ! no indent
      UCindt(i) = 0
   END DO

   ! keywords
   CALL inikey

   ! end string
   sclu = 210
   sgrp = 1
   clen = 4
   CALL wmsgtt(Msgfl, sclu, sgrp, sgrp, clen, cend1, i)
   WRITE(UEnd, 99001) cend1

   ! + + + OUTPUT FORMATS + + +
   99001 FORMAT(4A1)
   Cend = UEnd

END SUBROUTINE iniuci


SUBROUTINE inikey
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Initialize keyword locations

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! no keywords
   NUkwd = 0
   NUkwlc = 0

END SUBROUTINE inikey


SUBROUTINE keyuci(Nkwd, Lkwd, Pkwd, Ikwd, Irpt, Kwdlib, Kwddim, Kwdtyp, Ecnt, Kcnt)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Look for keywords in a UCI file, save results with uci

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nkwd
   INTEGER, INTENT(IN) :: Lkwd
   INTEGER, INTENT(IN) :: Pkwd
   INTEGER, INTENT(IN) :: Ikwd
   INTEGER, INTENT(IN) :: Irpt
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: Kwdlib
   INTEGER, INTENT(IN), DIMENSION(Nkwd) :: Kwddim
   INTEGER, INTENT(IN), DIMENSION(Nkwd) :: Kwdtyp
   INTEGER, INTENT(INOUT) :: Ecnt
   INTEGER, INTENT(INOUT) :: Kcnt

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: cend
   CHARACTER(1), DIMENSION(4) :: cend1
   CHARACTER(1), DIMENSION(12) :: ckey, cout
   INTEGER :: endflg, erec, i, i0, i1, i4, kwdno, lmov, lout, lpos, nrec, opnkwd, opnrec, retcod, &
         & rpos, sclu, sgrp
   CHARACTER(1), DIMENSION(20) :: txt1
   CHARACTER(80) :: ucibuf

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(cend1, cend)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, getend, getse, getuci, omsg, omstc, omsti, putkwd, zipc

   ! + + + ARGUEMENT DEFINITIONS + + +
   ! NKWD   - number of keywords to look for
   ! LKWD   - length of keywords
   ! PKWD   - offset to position of keyword on input
   ! IKWD   - type of base keyword
   ! IRPT   - which start at which copy of keyword
   ! KWDLIB - keyword values
   ! KWDDIM - max number of keyword occurences allowed
   ! KWDTYP - type of each keyword
   ! ECNT   - errors found count
   ! KCNT   - keyword found count

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! end keyword
   CALL getend(cend)
   ! no keywords found yet
   Kcnt = 0

   i0 = 0
   i1 = 1
   i4 = 4

   IF (Ikwd == 0) THEN
      ! start looking at first record
      nrec = 1
      erec = 0
   ELSE
      ! start looking where base is
      CALL getse(Ikwd, Irpt, nrec, erec)
   END IF

   lout = 12
   CALL zipc(lout, blnk, cout)
   CALL zipc(lout, blnk, ckey)
   IF (Lkwd < lout) THEN
      ! just update whats needed
      lmov = Lkwd
   ELSE
      ! truncate
      lmov = lout
   END IF

   ! cluster for problem messages
   sclu = 210
   ! no keyword open
   opnkwd = 0
   ! where to look for keyword in uci
   lpos = Pkwd + 1
   rpos = Pkwd + Lkwd
   Loop_1_1: DO

      ! get next non comment or blank record
      CALL getuci(i0, nrec, ucibuf)
      READ(ucibuf(lpos:rpos), 99001)(txt1(i), i = 1, Lkwd)
      ! see if this a wanted keyword
      kwdno = chkstr(Lkwd, Nkwd, txt1, Kwdlib)

      IF (kwdno > 0) THEN
         ! recognized, save the name
         i = (kwdno - 1) * Lkwd + 1
         CALL chrchr(lmov, Kwdlib(i), ckey)
         IF (UMessu > 0) THEN
            ! echo it
            IF (Ikwd < 100 .OR. UOutlv > 4) WRITE(UMessu, 99002) ucibuf(lpos:rpos)
         END IF
         IF (opnkwd > 0) THEN
            ! error - two data set headings found without an end between
            CALL omstc(lout, ckey)
            i = (opnkwd - 1) * Lkwd + 1
            CALL chrchr(lmov, Kwdlib(i), cout)
            CALL omstc(lout, cout)
            sgrp = 2
            CALL omsg(UMessu, UMsgfl, sclu, sgrp, Ecnt)
         END IF
         ! ok - remember the key to this line
         opnkwd = kwdno
         opnrec = nrec
      ELSE
         ! unrecognized, check for end
         endflg = chkstr(i4, i1, txt1, cend1)
         IF (endflg == 1) THEN
            ! found an end delimiter
            READ(ucibuf(lpos + i4:rpos + i4), 99001)(txt1(i), i = 1, Lkwd)
            kwdno = chkstr(Lkwd, Nkwd, txt1, Kwdlib)
            IF (kwdno > 0) THEN
               ! recognized
               IF (UMessu > 0) THEN
                  ! echo it
                  IF (Ikwd < 100 .OR. UOutlv > 4) WRITE(UMessu, 99002) ucibuf(lpos:rpos + 4)
               END IF
               ! check if delimiter matches the heading
               IF (opnkwd == 0) THEN
                  ! there was no preceding keyword
                  i = (kwdno - 1) * Lkwd + 1
                  CALL chrchr(lmov, Kwdlib(i), cout)
                  CALL omstc(lout, cout)
                  sgrp = 5
                  CALL omsg(UMessu, UMsgfl, sclu, sgrp, Ecnt)
               ELSE IF (kwdno/=opnkwd) THEN
                  ! end doesn't match heading
                  i = (kwdno - 1) * Lkwd + 1
                  CALL chrchr(lmov, Kwdlib(i), cout)
                  CALL omstc(lout, cout)
                  CALL omstc(lout, ckey)
                  sgrp = 6
                  CALL omsg(UMessu, UMsgfl, sclu, sgrp, Ecnt)
               ELSE
                  ! complete
                  CALL putkwd(Kwddim(kwdno), Kwdtyp(kwdno), ckey, opnrec, nrec, retcod)
                  IF (retcod/=0) THEN
                     ! too many occurances
                     i = (kwdno - 1) * Lkwd + 1
                     CALL chrchr(lmov, Kwdlib(i), cout)
                     CALL omstc(lout, cout)
                     CALL omsti(Kwddim(kwdno))
                     sgrp = 3
                     CALL omsg(UMessu, UMsgfl, sclu, sgrp, Ecnt)
                  END IF
                  opnkwd = 0
                  Kcnt = Kcnt + 1
               END IF
            END IF
            ! line is neither a data set heading or delimiter
         END IF
      END IF
      IF (nrec == erec) THEN

         IF (opnkwd > 0) THEN
            ! end of block was encountered before the end keyword was found
            CALL omstc(lout, ckey)
            sgrp = 7
            CALL omsg(UMessu, UMsgfl, sclu, sgrp, Ecnt)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   ! + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

   ! + + + OUTPUT FORMATS + + +
   99002 FORMAT(" FOUND ", a)

END SUBROUTINE keyuci


SUBROUTINE putkwd(Kwddim, Kwdtyp, Knam1, Srec, Erec, Retcod)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! save info about where a keyword was found

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Kwddim
   INTEGER, INTENT(IN) :: Kwdtyp
   CHARACTER(1), INTENT(IN), DIMENSION(12) :: Knam1
   INTEGER, INTENT(IN) :: Srec
   INTEGER, INTENT(IN) :: Erec
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   ! KWDDIM - max number of occurances allowed
   ! KWDTYP - type of keyword
   ! KNAM   - name of keyword
   ! SREC   - start rec of block
   ! EREC   - end rec of block
   ! RETCOD - return code - 0:added ok, 1:too many

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, newflg, nxtpos
   CHARACTER(12) :: kname

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! save name
   WRITE(kname, 99001) Knam1

   ! + + + OUTPUT FORMATS + + +
   99001 FORMAT(12A1)
   ! record type
   TYprec(Srec) = Kwdtyp

   Retcod = 0
   ! assume a new keyword
   newflg = 1

   IF (NUkwd > 0) THEN
      ! check if not new
      i = 0
      50 i = i + 1
      IF (kname == UKwd(i) .AND. Kwdtyp == UKwdty(i)) THEN
         ! already have this one
         newflg = 0
         nxtpos = UKwdfp(i)
         Loop_1_1: DO
            IF (UKwptn(nxtpos) == 0) THEN
               ! at the end of the chain
               IF (UKwdct(i) < Kwddim) THEN
                  ! room for another
                  UKwdct(i) = UKwdct(i) + 1
                  NUkwlc = NUkwlc + 1
                  UKwptn(nxtpos) = NUkwlc
                  UKwsrc(NUkwlc) = Srec
                  UKwerc(NUkwlc) = Erec
                  UKwptn(NUkwlc) = 0
               ELSE
                  ! no room for this one
                  Retcod = 1
               END IF
               ! force exit of this inner loop
               nxtpos = 0
            ELSE
               nxtpos = UKwptn(nxtpos)
            END IF
            IF (nxtpos <= 0) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
      IF (newflg == 1 .AND. i < NUkwd) GOTO 50
   END IF

   IF (newflg == 1) THEN
      ! a new keyword
      NUkwd = NUkwd + 1
      UKwd(NUkwd) = kname
      UKwdct(NUkwd) = 1
      UKwdty(NUkwd) = Kwdtyp
      NUkwlc = NUkwlc + 1
      UKwdfp(NUkwd) = NUkwlc
      UKwsrc(NUkwlc) = Srec
      UKwerc(NUkwlc) = Erec
      UKwptn(NUkwlc) = 0
   END IF

END SUBROUTINE putkwd


SUBROUTINE delkwd(Kwdtyp)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! delete info about where a keyword was found because this
   ! keyword no longer exists

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Kwdtyp

   !  + + + ARGUMENT DEFINITIONS + + +
   ! KWDTYP - type of keyword

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: found, i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Kwdtyp < 1000) THEN
      ! look for this keyword
      i = 0
      found = 0
      Loop_1_1: DO
         i = i + 1
         IF (UKwdty(i) == Kwdtyp) THEN
            ! this is the keyword to get rid of
            found = 1
            UKwdty(i) = 0
         END IF
         IF (found/=0) EXIT Loop_1_1
      END DO Loop_1_1
   ELSE
      ! look for any table of this kwdtyp
      i = 0
      Loop_1_2: DO
         i = i + 1
         ! get rid of this keyword
         IF (UKwdty(i) > Kwdtyp .AND. UKwdty(i) < Kwdtyp + 1000) UKwdty(i) = 0
         IF (i >= MXSKWD) EXIT Loop_1_2
      END DO Loop_1_2
   END IF

END SUBROUTINE delkwd


SUBROUTINE putolv(Outlev)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Save output level

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev

   !  + + + ARGUMENT DEFINITIONS + + +
   ! OUTLEV - output level

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   UOutlv = Outlev

END SUBROUTINE putolv


SUBROUTINE putuci(Ucibuf, Ltyprc, Lprerc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Save a UCI line and assoc info

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Ltyprc
   INTEGER, INTENT(IN) :: Lprerc

   !  + + + ARGUMENT DEFINITIONS + + +
   ! UCIBUF - UCI record
   ! LTYPRC - type of record: -2:blank line,
   ! -1:comment,
   ! 0:unknown,
   ! >0:something useful
   ! LPRERC - record to write this one after

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL putucx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = -1
   CALL putucx(Ucibuf, Ltyprc, Lprerc, i)

END SUBROUTINE putuci


SUBROUTINE putucx(Ucibuf, Ltyprc, Lprerc, Indent)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Save a UCI line and assoc info

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Ltyprc
   INTEGER, INTENT(IN) :: Lprerc
   INTEGER, INTENT(IN) :: Indent

   !  + + + ARGUMENT DEFINITIONS + + +
   ! UCIBUF - UCI record
   ! LTYPRC - type of record: -2:blank line,
   ! -1:comment,
   ! 0:unknown,
   ! >0:something useful
   ! LPRERC - record to write this one after
   ! INDENT - number of indented spaces removed from special action line
   ! or -1 if no change is to be made

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tcur, tnxt, tpre

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! save some stuff
   tnxt = NXtrec(Lprerc)
   tpre = Lprerc
   tcur = FRerec

   ! get prev rec straight
   IF (tpre > 0) NXtrec(tpre) = tcur
   ! get next rec straight
   IF (tnxt > 0) PRerec(tnxt) = tcur
   ! get the free rec straight
   FRerec = NXtrec(FRerec)
   PRerec(FRerec) = 0
   ! get the new rec straight
   UCim(tcur) = Ucibuf
   NXtrec(tcur) = tnxt
   PRerec(tcur) = tpre
   TYprec(tcur) = Ltyprc
   ! update indentation
   IF (Indent >= 0) UCindt(tcur) = Indent

END SUBROUTINE putucx


SUBROUTINE preuci(Lkey)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! given a key, return the key of the previous uci line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Lkey

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LKEY   - uci key

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Lkey = PRerec(Lkey)

END SUBROUTINE preuci


SUBROUTINE repuci(Lrec, Ucibuf)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! replace a UCI line, no change to assoc info

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lrec
   CHARACTER(80), INTENT(IN) :: Ucibuf

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LREC   - record to replace
   ! UCIBUF - new record

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! replace record
   UCim(Lrec) = Ucibuf

END SUBROUTINE repuci


SUBROUTINE repucx(Lrec, Ucibuf, Indent)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! replace a UCI line and its indentation, no change to other info

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lrec
   CHARACTER(80), INTENT(IN) :: Ucibuf
   INTEGER, INTENT(IN) :: Indent

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LREC   - record to replace
   ! UCIBUF - new record
   ! INDENT - number of spaces to indent line

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! replace record
   UCim(Lrec) = Ucibuf
   UCindt(Lrec) = Indent

END SUBROUTINE repucx


SUBROUTINE comkey(Lrec)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! comment out a UCI line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Lrec

   !  + + + ARGUMENT DEFINITIONS + + +
   ! LREC   - record to replace

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! comment out record
   TYprec(Lrec) = -1

END SUBROUTINE comkey


SUBROUTINE uciinp(Usrfl, Msgfl, Messu)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! Read a complete data set from the user's control input,
   ! identify comments and blank lines, save it in memory

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Usrfl
   INTEGER, INTENT(INOUT) :: Msgfl
   INTEGER, INTENT(IN) :: Messu

   !  + + + ARGUMENT DEFINITIONS + + +
   ! USRFL  - fortran unit number of file containing hspf input
   ! MSGFL  - unit number of message file containing info needed
   ! MESSU  - unit number of output file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(12), SAVE :: glokwd, spakwd

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: blnkfg, cmtfg, donefg, globfg, i, i132, i3, indent, len, nummov, prerec, spacfg, &
         & start, str, typrec
   CHARACTER(4) :: cend
   CHARACTER(256) :: fname
   CHARACTER(1), DIMENSION(3) :: stars
   CHARACTER(132) :: txt
   CHARACTER(1), DIMENSION(132) :: txt1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(txt, txt1)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: cknblv, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA glokwd/"GLOBAL"/
   DATA spakwd/"SPEC-ACTIONS"/

   !  + + + EXTERNALS + + +
   EXTERNAL iniuci, putucx, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   i132 = 132
   CALL zipc(i3, "*", stars)

   ! initialize in memory uci
   CALL iniuci(Msgfl, Messu, cend)

   ! store name of file as first comment line
   INQUIRE(UNIT = Usrfl, NAME=fname)
   len = len_trim(fname)
   str = scan(fname, "/", .TRUE.)
   IF (str == 0) str = scan(fname, "\", .TRUE.)
   txt = "*** " // fname(str + 1:len - 4)

   ! read until end of uci file
   spacfg = 0
   globfg = 0
   prerec = 1
   DO
      ! unknown type
      typrec = 0
      indent = 0
      ! see if this is a blank line
      blnkfg = cknblv(i132, txt1)
      IF (blnkfg == 0) THEN
         ! it is
         typrec = -2
      ELSE
         ! see if this is a comment line
         cmtfg = strfnd(i132, txt1, i3, stars)
         ! it is
         IF (cmtfg > 0) typrec = -1
      END IF

      IF (typrec == 0) THEN
         ! check for special actions block
         donefg = 0

         ! if the SPEC-ACTIONS keyword is found outside of the
         ! global block and at the start of a line, then all lines
         ! until the end of the block will be moved to start at no
         ! later than the third character.

         ! first check to see if we're in global block
         IF ((globfg == 0) .AND. (txt(1:12) == glokwd)) THEN
            ! we are now entering global block - start ignoring spakwd
            globfg = 1
            donefg = 1
         ELSE IF ((globfg == 1) .AND. (txt(1:4) == cend) .AND. (txt(5:16) == glokwd)) THEN
            ! now leaving global block - start looking for spakwd
            globfg = 0
            donefg = 1
         ELSE IF (globfg == 0) THEN
            ! look for spakwd
            IF ((spacfg == 0) .AND. (txt(1:12) == spakwd)) THEN
               ! found start of block
               spacfg = 1
               donefg = 1
            ELSE IF ((spacfg == 1) .AND. (txt(1:4) == cend) .AND. (txt(5:16) == spakwd)) THEN
               ! now leaving special actions block
               spacfg = -1
               donefg = 1
            END IF
         END IF

         IF ((donefg == 0) .AND. (spacfg == 1)) THEN
            ! this line is inside special action block

            start = cknblv(i132, txt1)
            IF (start > 3) THEN
               ! move to third character
               indent = start - 3
               nummov = 78
               ! move less than full 80 characters
               IF (start > 55) nummov = 133 - start
               ! move rest of active line
               DO i = 3, nummov + 2
                  txt1(i) = txt1(i + indent)
                  txt1(i + indent) = " "
               END DO
               ! set to max
               IF (indent > 52) indent = 52
            END IF
         END IF
      END IF

      ! save the record
      CALL putucx(txt(1:80), typrec, prerec, indent)
      prerec = prerec + 1

      ! next record
      READ(Usrfl, 99001, END=99999) txt

      ! + + + INPUT FORMATS + + +
      99001 FORMAT(a132)
   END DO

   ! end of file

   99999 END SUBROUTINE uciinp


SUBROUTINE delkwo(Kwdtyp, Kname)
   USE hspf_uci_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! delete info about where a keyword was found because this
   ! keyword no longer exists -- special case for an operation

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Kwdtyp
   CHARACTER(12), INTENT(IN) :: Kname

   !  + + + ARGUMENT DEFINITIONS + + +
   ! KWDTYP - type of keyword
   ! KNAME  - name of keyword

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: found, i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ! look for this keyword
   i = 0
   found = 0
   Loop_1_1: DO
      i = i + 1
      IF (Kname == UKwd(i) .AND. Kwdtyp == UKwdty(i)) THEN
         ! this is the keyword to get rid of
         found = 1
         UKwdty(i) = 0
      END IF
      IF (found/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE delkwo


SUBROUTINE clouci
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   ! close in memory uci file - free up space - dummy for f77

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE clouci
