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


SUBROUTINE ucigen(Hmsgfl, Outpfl, Updfil, Mkfils, Maxopn, Maxblk, Ecount, Wcount, Sedat, Sdatim, &
      & Edatim, Runmin, Outlev, Resmfg, Runfg, Emfg, Ihmfg, Rninfo, Nivls, Ivllib, &
      & Exgtab, Grptab, Opntab, Nxgrps, Ngrps, Nopns, Lkwopr, Nkwopr, Kwdopr, Spout)
   IMPLICIT NONE(TYPE, EXTERNAL)
   ! PARAMETER definitions
   INTEGER, PARAMETER :: MAXBK = 30

   !  + + + PURPOSE + + +
   !     process general run sections

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Hmsgfl
   INTEGER, INTENT(INOUT) :: Outpfl
   INTEGER, INTENT(IN) :: Updfil
   INTEGER, INTENT(IN) :: Mkfils
   INTEGER, INTENT(IN) :: Maxopn
   INTEGER, INTENT(IN) :: Maxblk
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Wcount
   INTEGER, INTENT(INOUT), DIMENSION(10) :: Sedat
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(INOUT), DIMENSION(5) :: Edatim
   INTEGER, INTENT(INOUT) :: Runmin
   INTEGER, INTENT(INOUT) :: Outlev
   INTEGER, INTENT(INOUT) :: Resmfg
   INTEGER, INTENT(INOUT) :: Runfg
   INTEGER, INTENT(INOUT) :: Emfg
   INTEGER, INTENT(INOUT) :: Ihmfg
   CHARACTER(80), INTENT(OUT) :: Rninfo
   INTEGER, INTENT(INOUT) :: Nivls
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Ivllib
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Exgtab
   INTEGER, INTENT(INOUT), DIMENSION(5, 10) :: Grptab
   INTEGER, INTENT(INOUT), DIMENSION(20, Maxopn) :: Opntab
   INTEGER, INTENT(INOUT) :: Nxgrps
   INTEGER, INTENT(INOUT) :: Ngrps
   INTEGER, INTENT(INOUT) :: Nopns
   INTEGER, INTENT(INOUT) :: Lkwopr
   INTEGER, INTENT(INOUT) :: Nkwopr
   CHARACTER(1), INTENT(INOUT), DIMENSION(8, Maxblk) :: Kwdopr
   INTEGER, INTENT(INOUT) :: Spout

   !  + + + ARGUMENT DEFINITIONS + + +
   !     HMSGFL - hspf message file unit number
   !     OUTPFL - status/error message unit number
   !     UPDFIL - update date file unit number
   !     MKFILS - flag to indicate if instruction files should be written,
   !                0-no,1-yes
   !     MAXOPN - maximum number of operations allowed
   !     ECOUNT - count of errors found
   !     WCOUNT - count of warnings found
   !     SEDAT  - start/end dates spec by user
   !     SDATIM - start date in hspf format
   !     EDATIM - end date in hspf format
   !     RUNMIN - span of run in minutes
   !     OUTLEV - run interpreter output level
   !     RESMFG - resume flag - 0:standard mode, 1:resume mode
   !     RUNFG  - run flag - 1:run with no errors
   !                         0:just interp
   !     EMFG   - english/metric units flag (english-1,metric-2)
   !     IHMFG  - IHM flag (normal-0,IHM control-1)
   !     RNINFO - character string of run information
   !     NIVLS  - number of intervals allowed
   !     IVLLIB - intervals allowed
   !     EXGTAB - ???
   !     GRPTAB - ???
   !     OPNTAB - ???
   !     NXGRPS - ???
   !     NGRPS  - ???
   !     NOPNS  - ???
   !     SPOUT  - special action output level

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, cont, i, i0, i1, initfg, j, kcnt, ktyp, lkwds, nkwds, sclu, sgrp
   INTEGER, DIMENSION(MAXBK) :: kwddim, kwdtyp
   CHARACTER(1), DIMENSION(12, MAXBK) :: kwdlib

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL catblk, chrchr, globlk, keyuci, putolv, seqblk, wmsgtt

   !     + + + PARAMTERS + + +

   !     + + + HISTORY + + +
   !     05/06/2004  BRB added IHMFG to allow no data range checking for WDM datasets

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     run block keyword info
   sclu = 201
   sgrp = 22
   initfg = 1
   clen = 80
   lkwds = 12
   Lkwopr = 8

   i = 0
   Nkwopr = 0
   Loop_1_1: DO
      i = i + 1
      CALL wmsgtt(Hmsgfl, sclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001)(kwdlib(j, i), j = 1, lkwds), kwddim(i), kwdtyp(i)

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(12A1, 2I4)
      IF (kwdtyp(i) == 100) THEN
         !         operation type keyword, save for use in opn seq block proc
         Nkwopr = Nkwopr + 1
         CALL chrchr(Lkwopr, kwdlib(1, i), Kwdopr(1, Nkwopr))
      END IF
      initfg = 0
      clen = 80
      IF (cont/=1) THEN
         nkwds = i
         !      WRITE(99,*) '   got keywords:',NKWDS

         !     locate the boundaries of each block of user's control input
         ktyp = 1
         CALL keyuci(nkwds, lkwds, i0, ktyp, i1, kwdlib, kwddim, kwdtyp, Ecount, kcnt)

         !     interval information
         Nivls = 19
         sgrp = 24
         initfg = 1
         clen = 80
         CALL wmsgtt(Hmsgfl, sclu, sgrp, initfg, clen, chstr1, cont)
         READ(chstr, 99002)(Ivllib(j), j = 1, Nivls)
         99002 FORMAT(20I4)

         !     save the output level
         !       force output level to zero
         IF (Mkfils == 0) Outlev = 0
         CALL putolv(Outlev)

         IF (Ecount == 0) THEN
            CALL globlk(Outpfl, Hmsgfl, Updfil, Ecount, Sedat, Sdatim, Edatim, Runmin, Outlev, &
                  & Spout, Resmfg, Runfg, Emfg, Rninfo, Ihmfg)

            !       process the category block
            CALL catblk(Outpfl, Outlev, Hmsgfl, Ecount)

            !       operation sequence block
            CALL seqblk(Outpfl, Hmsgfl, Nivls, Ivllib, Outlev, Runmin, Maxopn, Lkwopr, Nkwopr, &
                  & Kwdopr, Wcount, Ecount, Exgtab, Grptab, Opntab, Nxgrps, Ngrps, Nopns)
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE ucigen
