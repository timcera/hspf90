! SUBROUTINE deluci was moved from '../HIOUCI.F90'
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


! SUBROUTINE delkwd was moved from '../HIOUCI.F90'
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


! SUBROUTINE putuci was moved from '../HIOUCI.F90'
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


! SUBROUTINE preuci was moved from '../HIOUCI.F90'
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


! SUBROUTINE repuci was moved from '../HIOUCI.F90'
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


! SUBROUTINE repucx was moved from '../HIOUCI.F90'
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


! SUBROUTINE comkey was moved from '../HIOUCI.F90'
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


! SUBROUTINE delkwo was moved from '../HIOUCI.F90'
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
