FUNCTION opnno(Optyp, Lono, Hino, Maxopn, Opntab, Opst, Opnd)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Search opntab from opst thru opnd for operation of type optyp and
   !     op-type number in range lono thru hino.  return opnno of first
   !     operation found, zero if none found

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Maxopn
   CHARACTER(6), INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Lono
   INTEGER, INTENT(IN) :: Hino
   INTEGER, INTENT(IN), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - type of operation (PERNLD, IMPLND, etc)
   !     LONO   - ???
   !     HINO   - ???
   !     MAXOPN - ???
   !     OPNTAB - ???
   !     OPST   - ???
   !     OPND   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: op
   CHARACTER(6) :: opntbc

   !  + + + FUNCTIONS + + +
   INTEGER :: opnno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   opnno = 0

   !     whiledo op<= opnd and opnno= 0
   op = Opst
   Loop_1_1: DO
      !       check name
      WRITE(opntbc, 99001) Opntab(1, op), Opntab(2, op)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(a4, a2)
      IF (opntbc == Optyp) THEN
         !         name agrees
         !           number agrees
         IF (Lono <= Opntab(3, op) .AND. Hino >= Opntab(3, op)) opnno = op
      END IF
      op = op + 1
      IF (op > Opnd .OR. opnno/=0) EXIT Loop_1_1
   END DO Loop_1_1
   !     end whiledo

END FUNCTION opnno


SUBROUTINE toptno(Messu, Msgfl, Topfst, Toplst, Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check that the supplied target operation-type numbers, in an
   !     entry in the ext sources or network block, are valid

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Topfst
   INTEGER, INTENT(INOUT) :: Toplst
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of hspf message file
   !     TOPFST - ???
   !     TOPLST - ???
   !     ECOUNT - count(s) of specific errors

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 212
   !       handle blank oplst field
   IF (Toplst == 0) Toplst = Topfst

   !     check validity of opfst, oplst range
   IF (Topfst <= 0) THEN
      !       error - topfst must be positive
      CALL omsti(Topfst)
      sgrp = 8
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      Topfst = 1
   END IF

   IF (Toplst < Topfst) THEN
      !       error - toplst must be >= topfst
      CALL omsti(Toplst)
      CALL omsti(Topfst)
      sgrp = 9
      CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
      Toplst = Topfst
   END IF

END SUBROUTINE toptno


FUNCTION valno(Nvals, Vallib, Val)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check whether a given integer value val is equal to a value in
   !     a library vallib.  return the value no., zero if not found

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN), DIMENSION(Nvals) :: Vallib
   INTEGER, INTENT(IN) :: Val

   !  + + + ARGUMENT DEFINITIONS + + +
   !     NVALS  - ???
   !     VALLIB - ???
   !     VAL    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +
   INTEGER :: valno

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   valno = 0

   !     whiledo i<= nvals and valno= 0
   i = 0
   Loop_1_1: DO
      i = i + 1
      !         a match
      IF (Val == Vallib(i)) valno = i
      !       loop back if needed
      IF (i >= Nvals .OR. valno/=0) EXIT Loop_1_1
   END DO Loop_1_1
   !     end whiledo

END FUNCTION valno


SUBROUTINE tagval(Ctagin, Negfg, Messu, Msgfl, Sclu, Bgrp, Ecount, Val)
   USE hspf_category_state, ONLY: &
         ncat, &
         cattg1
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PHCAT.INC'

   !  + + + PURPOSE + + +
   !     Look at a supplied character value.  If it's an integer, return the
   !     value, if character return the index in the table of tags.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(2), INTENT(IN) :: Ctagin
   INTEGER, INTENT(IN) :: Negfg
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Bgrp
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Val

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CTAGIN - input subscript in variable form
   !     NEGFG  - if 1, then return value is negative if CTAGIN is integer
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of hspf message file
   !     SCLU   -
   !     BGRP   - base screen-group number of error messages
   !     ECOUNT -
   !     VAL    -

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: charfg, i2, sgrp
   CHARACTER(2) :: ltag
   CHARACTER(1), DIMENSION(2) :: ltag1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ltag1, ltag)

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chkstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i2 = 2
   charfg = 0

   ltag = Ctagin
   READ(ltag, 99001, ERR=100) Val

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i2)
   GOTO 200

   !     value is not integer, so try reading as a tag
   100 charfg = 1
   IF (NCat > 0) THEN
      !       there are tags to try
      Val = chkstr(i2, NCat, ltag1, CAttg1)
      IF (Val == 0) THEN
         !         error - invalid tag
         sgrp = Bgrp
         CALL omstc(i2, ltag1)
         CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
         Val = -999
      END IF
   ELSE
      !       error - there are no tags
      sgrp = Bgrp + 1
      CALL omstc(i2, ltag1)
      CALL omsg(Messu, Msgfl, Sclu, sgrp, Ecount)
      Val = -999
   END IF

   !       negate
   200 IF ((Negfg == 1) .AND. (charfg == 0)) Val = -Val

END SUBROUTINE tagval
