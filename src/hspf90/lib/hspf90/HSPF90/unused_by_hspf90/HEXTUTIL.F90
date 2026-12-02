! SUBROUTINE uciget was moved from '../HEXTUTIL.F90'
SUBROUTINE uciget(Ucifl, Hmsgfl, Outpfl, Ecount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     read uci from file, find major keywords

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Ucifl
   INTEGER, INTENT(IN) :: Hmsgfl
   INTEGER, INTENT(IN) :: Outpfl
   INTEGER, INTENT(INOUT) :: Ecount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UCIFL  - users control input unit number
   !     HMSGFL - hspf message file unit number
   !     OUTPFL - status/error message unit number
   !     ECOUNT - count of errors found

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   INTEGER :: clen, cont, i0, i1, initfg, kcnt, sclu, sgrp
   INTEGER, DIMENSION(1) :: kwddim, kwdtyp
   CHARACTER(1), DIMENSION(12) :: kwdlib

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL keyuci, uciinp, wmsgtt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   CALL uciinp(Ucifl, Hmsgfl, Outpfl)
   !     get major keywords (RUN)
   sclu = 201
   sgrp = 21
   initfg = 1
   clen = 20
   CALL wmsgtt(Hmsgfl, sclu, sgrp, initfg, clen, chstr1, cont)
   READ(chstr, 99001) kwdlib, kwddim, kwdtyp

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12A1, 2I4)
   !     look for major keywords
   clen = 4
   CALL keyuci(i1, clen, i0, i0, i1, kwdlib, kwddim, kwdtyp, Ecount, kcnt)

END SUBROUTINE uciget
