!     qtscn1.f 2.1 9/4/91

SUBROUTINE qrespm(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Ival, Rval, Cval, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal and character strings.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Inum), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum), INTENT(INOUT) :: Rval
   INTEGER, DIMENSION(Cnum, 3), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - character string containing integer, real, and character
   !  responses in the order described by the message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA blnk/" "/

   !  + + + EXTERNALS + + +
   EXTERNAL qrespx, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 80
   CALL zipc(i, blnk, Tbuff)

   CALL qrespx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Ival, Rval, Cval, Tbuff)

END SUBROUTINE qrespm


SUBROUTINE qrespx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Ival, Rval, Cval, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal and character strings.  Uses
   !  existing TBUFF for initial values.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Inum), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum), INTENT(INOUT) :: Rval
   INTEGER, DIMENSION(Cnum, 3), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - character string containing integer, real, and character
   !  responses in the order described by the message file,
   !  calling program may pass initial values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow, scnfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   scnfg = 0

   CALL qrescx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, nrow, scnfg, Ival, Rval, Cval, Tbuff)

END SUBROUTINE qrespx


SUBROUTINE qrescn(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Nrow, Scnfg, Ival, Rval, Cval, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal and character strings.  May
   !  be called with many rows of data and used in screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescx, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   blnk = " "
   i = Nrow * 80
   CALL zipc(i, blnk, Tbuff)
   CALL qrescx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Nrow, Scnfg, Ival, Rval, Cval, Tbuff)

END SUBROUTINE qrescn


SUBROUTINE qrescx(Umesfl, Sclu, Sgrp, Inum, Rnum, Cnum, Nrow, Scnfg, Ival, Rval, Cval, Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal and character strings.  Uses
   !  existing TBUFF for initial values.  May be called with many
   !  rows of data and used in screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dnum
   REAL(KIND=REAL64), DIMENSION(1) :: dval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dnum = 1

   CALL qrescr(Umesfl, Sclu, Sgrp, Inum, Rnum, dnum, Cnum, Nrow, Scnfg, Ival, Rval, dval, Cval, &
         & Tbuff)

END SUBROUTINE qrescx


SUBROUTINE qrescd(Messfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Ival, Rval, Dval, Cval, &
      & Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal, double precision, and character
   !  strings.  May be called with many rows of data and used in
   !  screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  DNUM   - number of double precision responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL   - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(1) :: bk
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   bk(1) = " "
   i = 80 * Nrow
   CALL zipc(i, bk(1), Tbuff)

   CALL qrescr(Messfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Ival, Rval, Dval, Cval, &
         & Tbuff)

END SUBROUTINE qrescd


SUBROUTINE qrescr(Umesfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Ival, Rval, Dval, Cval, &
      & Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal, double precision, and character
   !  strings.  Uses existing TBUFF for initial values.  May be called
   !  with many rows of data and used in screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(80, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  DNUM   - number of double precision responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL   - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: tlen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qrescz

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tlen = 80
   CALL qrescz(Umesfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, tlen, Ival, Rval, Dval, &
         & Cval, Tbuff)

END SUBROUTINE qrescr


SUBROUTINE qrescz(Umesfl, Sclu, Sgrp, Inum, Rnum, Dnum, Cnum, Nrow, Scnfg, Tlen, Ival, Rval, Dval, &
      & Cval, Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine prompts a user for a response that contains any
   !  combination of integer, decimal, double precision, and character
   !  strings.  Uses existing TBUFF for initial values.  May be called
   !  with many rows of data and used in screen mode.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Umesfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Scnfg
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UMESFL - Fortran unit number of users message file
   !  SCLU   - screen cluster number on WDM-message file
   !  SGRP   - screen group number in cluster
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  DNUM   - number of double precision responses
   !  CNUM   - number of character responses
   !  NROW   - number or rows of responses
   !  SCNFG  - indicator flag for type of input processing
   !  0 - process one line at a time
   !  1 - process a screen at a time
   !  TLEN   - length of character buffer string
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL   - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  TBUFF  - array of character strings containing integer, real, and
   !  character responses in the order described by the
   !  message file

   !  + + + PARAMETERS + + +
   !  INCLUDE 'PMXERR.INC'

   !  + + + COMMON BLOCKS + + +
   !  INCLUDE 'COLOR.INC'

   INCLUDE 'PMESFL.INC'
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: class, errflg, i, i1, i78, ilin, ind, ipos, iret, j, k, l, lmxrsl, lrow, lsclu, &
         & lsgrp, nlin, sglchr
   INTEGER, DIMENSION(MXFLD) :: lcol, llin

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +
   !  INTRINSIC   MOD

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, prntxt, wmsgtp, zedit1, zedt0m, zfilvl, zflout, zipi, zscdef

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sglchr = 0
   i1 = 1
   i78 = 78
   !  screen cluster for general messages
   lsclu = 4
   !  set local version of max response buffer length to remove
   !  any chance of parameter MXRSLN being modified
   lmxrsl = MXRSLN

   IF (Nrow == 0) THEN
      !     error, full screen wont work, print message
      lsgrp = 89
      CALL prntxt(MESSFL, lsclu, lsgrp)
   ELSE
      Loop_1_1: DO
         !        ok to do full screen
         CALL wmsgtp(Umesfl, Sclu, Sgrp, class, errflg)
         CALL zscdef(Inum, Rnum, Cnum, Dnum, Nrow, Ival, Rval, Dval, Cval)
         CALL zipi(NFlds, i1, llin)
         ipos = 1
         DO i = 1, NFlds
            lcol(i) = ipos
            ipos = ipos + FLen(i)
         END DO

         !           put TBUFF values in data arrays
         IF (lenstr(Tlen, Tbuff(1, 1)) > 0) CALL zfilvl(class, Nrow, Tlen, Tbuff, Nrow, Inum, Rnum,&
               & Dnum, Cnum, NFlds, lcol, FLen, llin, FTyp, FDval, CCnt, lmxrsl, RSpstr, APos, Ival&
               , &
               & Rval, Dval, Cval)
         !        put data arrays in screen text
         CALL zflout(class, Inum, Rnum, Dnum, Cnum, Nrow, Tlen, NFlds, Tbuff, lcol, Ival, Rval, &
               & Dval, Cval)
         IF (class == 1) THEN
            !           PRM1 type screen
            CALL zedt0m(sglchr, iret)
            nlin = ZMnnli
            ilin = 1
         ELSE IF (class == 2) THEN
            !           PRM2 type screen
            CALL zedit1(Nrow, iret)
            nlin = Nrow
            ilin = NMhdrw + 1
         END IF
         IF (iret/=-1) THEN
            CALL zfilvl(class, nlin, i78, ZMntx1(1, ilin), Nrow, Inum, Rnum, Dnum, Cnum, NFlds, &
                  & SCol, FLen, FLin, FTyp, FDval, CCnt, lmxrsl, RSpstr, APos, Ival, Rval, &
                  & Dval, Cval)
            DO i = 1, NFlds
               !              put values back in TBUFF
               j = SCol(i)
               k = lcol(i)
               DO lrow = 1, Nrow
                  IF (class == 1) THEN
                     l = FLin(i)
                  ELSE IF (class == 2) THEN
                     !                    PRM2 type screen
                     l = NMhdrw + lrow
                  END IF
                  CALL chrchr(FLen(i), ZMntx1(j, l), Tbuff(k, lrow))
               END DO
            END DO
            !           fill in CVAL with lengths and locations of responses.
            DO i = 1, NFlds
               ind = APos(i)
               IF (FTyp(i) == FTc .AND. ind <= Cnum) THEN
                  !                 fill in rest of CVAL
                  DO CRow = 1, Nrow
                     Cval(ind, 2, CRow) = lcol(i)
                     Cval(ind, 3, CRow) = FLen(i)
                  END DO
               END IF
            END DO
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE qrescz


SUBROUTINE colini
   USE hspf_screen_color_state, ONLY: &
         frs, &
         bks, &
         colarr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine initializes the colors to be used in the program

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, prmind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +
   !  (none)

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt, colset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  assign colors from TERM.DAT or default
   DO i = 1, 13
      prmind = i + 21
      CALL anprgt(prmind, COlarr(i))
   END DO

   !  set to standard colors to start
   CALL colset(FRs, BKs)

END SUBROUTINE colini


SUBROUTINE qscset(Inum, Rnum, Dnum, Cnum, Nmflds, Uimin, Uimax, Uidef, Urmin, Urmax, Urdef, Udmin, &
      & Udmax, Uddef, Vlinfg, Uccnt, Ucdef, Ustrln, Urspst)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to set common block values for full screen limits as
   !  defined by user (bypassing assignment from message file)

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nmflds
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uimin
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uimax
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Uidef
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urmin
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urmax
   REAL, DIMENSION(Rnum), INTENT(IN) :: Urdef
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Udmin
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Udmax
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Uddef
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Vlinfg
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Uccnt
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Ucdef
   INTEGER, DIMENSION(Nmflds), INTENT(IN) :: Ustrln
   CHARACTER(1), DIMENSION(*), INTENT(IN) :: Urspst

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields
   !  RNUM   - number of real fields
   !  DNUM   - number of double precision fields
   !  CNUM   - number of character fields
   !  NMFLDS - number of fields for this screen
   !  UIMIN  - array of context-specific integer minimum values
   !  UIMAX  - array of context-specific integer maximum values
   !  UIDEF  - array of context-specific integer default values
   !  URMIN  - array of context-specific real minimum values
   !  URMAX  - array of context-specific real maximum values
   !  URDEF  - array of context-specific real default values
   !  UDMIN  - array of context-specific double precision minimum values
   !  UDMAX  - array of context-specific double precision maximum values
   !  UDDEF  - array of context-specific double precision default values
   !  VLINFG - valid/invalid flag, 1- valid, 2- invalid, (0- none)
   !  UCCNT  - array of context-specific valid responses for each field
   !  UCDEF  - array of context-specific default responses for character fields
   !  USTRLN - array of context-specific lengths of responses
   !  URSPST - context-specific string of valid responses

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i1, urspln

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qscstc, qscstd, qscsti, qscstr, qscstv

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   !  set screen parameters init flag to 'on' for this field
   SPinit = 1

   !  set integer field parameters
   CALL qscsti(Inum, i1, Uimin, Uimax, Uidef)

   !  set real field parameters
   CALL qscstr(Rnum, i1, Urmin, Urmax, Urdef)

   !  set double precision field parameters
   CALL qscstd(Dnum, i1, Udmin, Udmax, Uddef)

   !  set character field parameters
   CALL qscstc(Cnum, i1, Ucdef)

   !  set valid/invalid parameters for all fields
   urspln = 960
   CALL qscstv(Nmflds, i1, Vlinfg, Uccnt, Ustrln, urspln, Urspst)

END SUBROUTINE qscset


SUBROUTINE qscsti(Inum, Ipos, Uimin, Uimax, Uidef)
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block Integer values for full screen limits as
   !  definied by user (bypassing assignment from message file).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ipos
   INTEGER, INTENT(IN), DIMENSION(Inum) :: Uimin
   INTEGER, INTENT(IN), DIMENSION(Inum) :: Uimax
   INTEGER, INTENT(IN), DIMENSION(Inum) :: Uidef

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields
   !  IPOS   - offset position within integer fields to set parameters
   !  UIMIN  - array of context-specific integer minimum values
   !  UIMAX  - array of context-specific integer maximum values
   !  UIDEF  - array of context-specific integer default values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Inum
      !     set min/max/default for this integer field
      j = Ipos + i - 1
      IMin(j) = Uimin(i)
      IMax(j) = Uimax(i)
      IDef(j) = Uidef(i)
   END DO

END SUBROUTINE qscsti


SUBROUTINE qscstr(Rnum, Rpos, Urmin, Urmax, Urdef)
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block Real values for full screen limits as
   !  definied by user (bypassing assignment from message file).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rpos
   REAL, INTENT(IN), DIMENSION(Rnum) :: Urmin
   REAL, INTENT(IN), DIMENSION(Rnum) :: Urmax
   REAL, INTENT(IN), DIMENSION(Rnum) :: Urdef

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields
   !  RPOS   - offset position within real fields to set parameters
   !  URMIN  - array of context-specific real minimum values
   !  URMAX  - array of context-specific real maximum values
   !  URDEF  - array of context-specific real default values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Rnum
      !     set min/max/default for this integer field
      j = Rpos + i - 1
      RMin(j) = Urmin(i)
      RMax(j) = Urmax(i)
      RDef(j) = Urdef(i)
   END DO

END SUBROUTINE qscstr


SUBROUTINE qscstd(Dnum, Dpos, Udmin, Udmax, Uddef)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block Double Precision values for full screen limits as
   !  definied by user (bypassing assignment from message file).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dpos
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Dnum) :: Udmin
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Dnum) :: Udmax
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Dnum) :: Uddef

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields
   !  DPOS   - offset position within double precision fields to set parameters
   !  UDMIN  - array of context-specific double precision minimum values
   !  UDMAX  - array of context-specific double precision maximum values
   !  UDDEF  - array of context-specific double precision default values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Dnum
      !     set min/max/default for this integer field
      j = Dpos + i - 1
      DMin(j) = Udmin(i)
      DMax(j) = Udmax(i)
      DDef(j) = Uddef(i)
   END DO

END SUBROUTINE qscstd


SUBROUTINE qscstc(Cnum, Cpos, Ucdef)
   USE hspf_screen_field_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block Character order defaults for full screen limits as
   !  definied by user (bypassing assignment from message file).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cpos
   INTEGER, INTENT(IN), DIMENSION(Cnum) :: Ucdef

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields
   !  CPOS   - offset position within character fields to set parameters
   !  UCDEF  - array of context-specific character order default values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Cnum
      IF (Ucdef(i) > 0) THEN
         !        set default only, valid/invalid set elsewhere
         j = Cpos + i - 1
         CDef(j) = Ucdef(i)
      END IF
   END DO

END SUBROUTINE qscstc


SUBROUTINE qscstv(Nmflds, Fpos, Vlinfg, Uccnt, Ustrln, Urspln, Urspst)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set valid/invalid common block values for full screen limits as
   !  definied by user (bypassing assignment from message file).

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Nmflds
   INTEGER, INTENT(IN) :: Fpos
   INTEGER, INTENT(IN), DIMENSION(Nmflds) :: Vlinfg
   INTEGER, INTENT(IN), DIMENSION(Nmflds) :: Uccnt
   INTEGER, INTENT(IN), DIMENSION(Nmflds) :: Ustrln
   INTEGER, INTENT(IN) :: Urspln
   CHARACTER(1), DIMENSION(Urspln), INTENT(IN) :: Urspst

   !  + + + ARGUMENT DEFINITIONS + + +
   !  NMFLDS - number of fields for this screen
   !  FPOS   - offset position within all fields on screen
   !  VLINFG - valid/invalid flag, 1- valid, 2- invalid, (0- none)
   !  UCCNT  - array of context-specific valid responses for each field
   !  USTRLN - array of context-specific lengths of responses
   !  URSPLN - total length of context-specific valid responses
   !  URSPST - context-specific string of valid responses

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ip1, ip2, j, lfld, lrspos, ltlen, rslen, rspos, urepos, urspos

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wmspiv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wmspis

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   urspos = 1

   rspos = 0
   IF (Fpos > 1) THEN
      !     may need to adjust offset position within response buffer
      i = Fpos
      Loop_1_1: DO
         !        find position in response buffer of last field prior to FPOS
         i = i - 1
         IF (FDval(i) > 0) THEN
            !           valid responses exist, determine ending position
            CALL wmspis(FDval(i), rspos, rslen)
            rspos = rspos + rslen
         ELSE IF (FDinv(i) > 0) THEN
            !           invalid responses exist, determine ending position
            CALL wmspis(FDinv(i), rspos, rslen)
            rspos = rspos + rslen
         END IF
         IF (i <= 1 .OR. rspos/=0) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   !       start at beginning of respose buffer
   IF (rspos == 0) rspos = 1

   lfld = Fpos + Nmflds - 1
   IF (lfld < NFlds) THEN
      !     more fields exist after ones being set here,
      !     may need to adjust their positions within response buffer
      ltlen = 0
      DO i = 1, Nmflds
         !        sum total length of user supplied responses
         !           responses being supplied for this field, add to total length
         IF (Vlinfg(i) > 0) ltlen = ltlen + Uccnt(i) * Ustrln(i)
      END DO
      !     set ending position of user supplied responses
      urepos = rspos + ltlen
      !     determine start position in response buffer
      !     of fields after those being set here
      lrspos = 0
      ltlen = 0
      DO i = lfld + 1, NFlds
         !        check for valid/invalid responses of later fields
         IF (FDval(i) > 0 .OR. FDinv(i) > 0) THEN
            !           responses exist
            IF (FDval(i) > 0) THEN
               !              field after those being set contains valid responses
               CALL wmspis(FDval(i), j, rslen)
               ltlen = ltlen + rslen
            ELSE IF (FDinv(i) > 0) THEN
               !              field after those being set contains invalid responses
               CALL wmspis(FDinv(i), j, rslen)
               ltlen = ltlen + rslen
            END IF
            !             first field, after those being set, containing responses
            IF (lrspos == 0) lrspos = j
         END IF
      END DO

      IF (lrspos > 0 .AND. urepos/=lrspos) THEN
         !        need to shift remaining fields responses in buffer
         IF (urepos < lrspos) THEN
            !           need to shift remaining fields to the left
            DO i = 1, ltlen
               !              shift each character in buffer
               ip1 = urepos + i - 1
               ip2 = lrspos + i - 1
               RSpstr(ip1) = RSpstr(ip2)
            END DO
         ELSE IF (lrspos > 0 .AND. urepos > lrspos) THEN
            !           need to shift remaining fields to the right
            DO i = ltlen, 1, -1
               !              shift each character in buffer
               ip1 = urepos + i - 1
               ip2 = lrspos + i - 1
               RSpstr(ip1) = RSpstr(ip2)
            END DO
         END IF
         ip1 = urepos - lrspos
         DO i = lfld + 1, NFlds
            !           adjust start position in buffer for remaining fields
            IF (FDval(i) > 0) THEN
               !              valid responses
               CALL wmspis(FDval(i), j, rslen)
               j = j + ip1
               !              save adjusted start position in buffer
               FDval(i) = wmspiv(j, rslen)
            ELSE IF (FDinv(i) > 0) THEN
               !              invalid responses
               CALL wmspis(FDinv(i), j, rslen)
               j = j + ip1
               !              save adjusted start position in buffer
               FDval(i) = wmspiv(j, rslen)
            END IF
         END DO
      END IF
   END IF

   DO i = 1, Nmflds
      !     set valid/invalid responses for all type fields
      j = Fpos + i - 1
      IF (Vlinfg(i) > 0) THEN
         !        valid/invalid responses exist for this field
         CCnt(j) = Uccnt(i)
         rslen = Uccnt(i) * Ustrln(i)
         IF (Vlinfg(i) == 1) THEN
            !           valid responses, default?
            FDval(j) = wmspiv(rspos, rslen)
         ELSE
            !           invalid responses
            FDinv(j) = wmspiv(rspos, rslen)
         END IF
         CALL chrchr(rslen, Urspst(urspos), RSpstr(rspos))
         urspos = urspos + rslen
         rspos = rspos + rslen
      ELSE
         !        no valid/invalid responses for this field
         FDval(j) = 0
         FDinv(j) = 0
      END IF
   END DO

END SUBROUTINE qscstv


SUBROUTINE queset(Uquest)
   USE hspf_response_state, ONLY: &
         quinit, &
         quest
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to set common block value for full screen question
   !  as defined by user (bypassing assignment from message file)

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(1), DIMENSION(78), INTENT(IN) :: Uquest

   !  + + + ARGUMENT DEFINITIONS + + +
   !  UQUEST - user defined question for full screen

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set question initialized flag to on
   QUinit = 1

   !  put user defined question into common block question
   i = 78
   CALL chrchr(i, Uquest, QUest)

END SUBROUTINE queset


SUBROUTINE hlpset(Messfl, Sclu, Sgrp, Class)
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  set help for a screen from a cluster besides the
   !  one for that screen

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(IN) :: Class

   !  + + + ARGUMENT DEFINITIONS + + +
   !  MESSFL - Fortran unit number for message file
   !  SCLU   - cluster containing help message
   !  SGRP   - group containing help message
   !  CLASS  - type of screen containing help message

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dpos, drec, id

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdptcl

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wmsidp, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Class == 1 .OR. Class == 2) THEN
      id = 15
   ELSE IF (Class == 3) THEN
      id = 2
   ELSE IF (Class == 4 .OR. Class == 5) THEN
      id = 6
   END IF
   !  get record and offset for start of help information
   CALL wmsidp(Messfl, Sclu, Sgrp, id, drec, dpos)
   !  store record and offset in pointer to help info
   GPtr = wdptcl(drec, dpos)
   IF (GPtr > 0) THEN
      !     increment parameter init flag to indicate help is set
      HPinit = 1
      !     make help available
      CALL zstcma(1, 1)
   END IF

END SUBROUTINE hlpset


SUBROUTINE initm(Inum, Rnum, Cnum, Ival, Rval, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize the integer, real, and character arguments
   !  for full screen calls (QRESPM, QRESPX, QRESCN, QRESCX).
   !  Minimum number for each type of response is 1.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Ival
   REAL, DIMENSION(Rnum), INTENT(IN) :: Rval
   INTEGER, DIMENSION(Cnum, 3), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer responses (minimum of 1)
   !  RNUM   - number of real responses (minimum of 1)
   !  CNUM   - number of character responses (minimum of 1)
   !  IVAL   - array for integer responses of size INUM
   !  RVAL   - array for real responses of size RNUM
   !  CVAL   - array for information about character
   !  responses of size CNUM,3
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character
   !  response in buffer of responses
   !  (_,3) - length of character response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dnum
   REAL(KIND=REAL64), DIMENSION(1) :: dval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL initmd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dnum = 1

   CALL initmd(Inum, Rnum, dnum, Cnum, Ival, Rval, dval, Cval)

END SUBROUTINE initm


SUBROUTINE initmd(Inum, Rnum, Dnum, Cnum, Ival, Rval, Dval, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Initialize the integer, real, double precision, and
   !  character arguments for full screen calls (QRESCR, QRESCD,
   !  QRESCZ).  Minimum number for each type of response is 1.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Inum), INTENT(IN) :: Ival
   REAL, DIMENSION(Rnum), INTENT(IN) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(IN) :: Dval
   INTEGER, DIMENSION(Cnum, 3), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer responses (minimum of 1)
   !  RNUM   - number of real responses (minimum of 1)
   !  DNUM   - number of double precision responses (minimum of 1)
   !  CNUM   - number of character responses (minimum of 1)
   !  IVAL   - array for integer responses of size INUM
   !  RVAL   - array for real responses of size RNUM
   !  DVAL   - array for double precision responses of size DNUM
   !  CVAL   - array for information about character
   !  responses of size CNUM,3
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character
   !  response in buffer of responses
   !  (_,3) - length of character response

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: czip, izip
   REAL(KIND=REAL64), SAVE :: dzip
   REAL, SAVE :: rzip

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA izip, czip, rzip, dzip/ -999, 1, -999.0, -999.0/

   !  + + + EXTERNALS + + +
   EXTERNAL zipd, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Inum > 0) CALL zipi(Inum, izip, Ival)
   IF (Rnum > 0) CALL zipr(Rnum, rzip, Rval)
   IF (Dnum > 0) CALL zipd(Dnum, dzip, Dval)
   IF (Cnum > 0) THEN
      CALL zipi(Cnum, czip, Cval(1, 1))
      CALL zipi(Cnum, czip, Cval(1, 2))
      CALL zipi(Cnum, czip, Cval(1, 3))
   END IF

END SUBROUTINE initmd
