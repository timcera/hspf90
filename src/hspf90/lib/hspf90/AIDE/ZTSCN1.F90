!     ztscn1.f 2.1 9/4/91

SUBROUTINE zscdef(Inum, Rnum, Cnum, Dnum, Nrow, Ival, Rval, Dval, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state, ONLY: r0min, &
         d0min
   USE hspf_screen_field_state, ONLY: nflds, &
         idef, &
         cdef, &
         apos, &
         rdef, &
         ddef, &
         ftc, &
         fti, &
         ftr, &
         ftd, &
         ftyp
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXFLD.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(INOUT), DIMENSION(Inum, Nrow) :: Ival
   REAL, INTENT(INOUT), DIMENSION(Rnum, Nrow) :: Rval
   REAL(KIND=REAL64), INTENT(INOUT), DIMENSION(Dnum, Nrow) :: Dval
   INTEGER, INTENT(INOUT), DIMENSION(Cnum, 3, Nrow) :: Cval
   !
   ! Local variable declarations
   !
   INTEGER :: i, ind, j
   !
   ! End of declarations
   !

   !  set default values for full screen arrays

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM  - number of integer fields
   !  RNUM  - number of real fields
   !  CNUM  - number of character fields
   !  DNUM  - number of double precision fields
   !  NROW  - number of rows of data
   !  IVAL  - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL  - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL  - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL  - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in menu text
   !  (_,3) - length of character response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  numeric constants

   !  + + + LOCAL VARIABLES + + +

   !  + + + INTRINSICS + + +

   !  + + + END SPECFICATIONS + + +

   DO j = 1, Nrow
      DO i = 1, NFlds
         ind = APos(i)
         IF (FTyp(i) == FTi) THEN
            !           integer field
            !             value undefined, use default
            IF (Ival(ind, j) == -999) Ival(ind, j) = IDef(ind)

         ELSE IF (FTyp(i) == FTr) THEN
            !           real field
            !             value undefined, use default
            IF (abs(Rval(ind, j) + 999.0) < R0min) Rval(ind, j) = RDef(ind)

         ELSE IF (FTyp(i) == FTd) THEN
            !           double precision field
            !             field value undefined, use default
            IF (abs(Dval(ind, j) + 999.0) < D0min) Dval(ind, j) = DDef(ind)

         ELSE IF (FTyp(i) == FTc) THEN
            !           character field
            !             value undefined, use default
            IF (Cval(ind, 1, j) == -999) Cval(ind, 1, j) = CDef(ind)

         END IF
      END DO
   END DO

END SUBROUTINE zscdef


SUBROUTINE zflout(Class, Inum, Rnum, Dnum, Cnum, Nrow, Olen, Lnflds, Obuff, Lcol, Ival, Rval, &
      Dval, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state, ONLY: r0min, &
         d0min
   USE hspf_screen_field_state, ONLY: nflds, &
         scol, &
         flen, &
         nmhdrw, &
         apos, &
         flin, &
         fdval, &
         ftc, &
         fti, &
         ftr, &
         ftd, &
         ftyp
   USE hspf_zcntrl_state, ONLY: mxrsln, &
         rspstr, &
         zmntx1
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  fills menu text for use in EMIFE routines

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Class
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Olen
   INTEGER, INTENT(IN) :: Lnflds
   CHARACTER(1), DIMENSION(Olen, Nrow), INTENT(IN) :: Obuff
   INTEGER, INTENT(IN), DIMENSION(Lnflds) :: Lcol
   INTEGER, DIMENSION(Inum, Nrow), INTENT(IN) :: Ival
   REAL, DIMENSION(Rnum, Nrow), INTENT(IN) :: Rval
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(IN) :: Dval
   INTEGER, DIMENSION(Cnum, 3, Nrow), INTENT(IN) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CLASS  - type of screen (1- PRM1, 2- PRM2)
   !  INUM   - number of integer fields
   !  RNUM   - number of real fields
   !  CNUM   - number of character fields
   !  DNUM   - number of double precision fields
   !  NROW   - number of rows of data
   !  OLEN   - output buffer length
   !  LNFLDS - number of data fields
   !  OBUFF  - output buffer, may contain data to put in menu text
   !  LCOL   - starting positions in OBUFF of data
   !  IVAL   - array containing integer responses, calling routine
   !  may pass initial values
   !  RVAL   - array containing real responses, calling routine may
   !  pass initial values
   !  DVAL   - array containing double precision responses, calling
   !  routine may pass initial values
   !  CVAL   - array containing information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in menu text
   !  (_,3) - length of character response

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: none

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ind, j, just, k, l, lmxrsl, lrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA none/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, decchr, dprchr, intchr, zchrch

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   just = 0
   !  set local version of max response buffer length to remove
   !  any chance of parameter MXRSLN being modified
   lmxrsl = MXRSLN

   DO lrow = 1, Nrow
      !     loop to fill rest of output buffer.
      DO i = 1, NFlds
         j = SCol(i)
         ind = APos(i)
         IF (Class == 1) THEN
            !           PRM1 type screen
            l = FLin(i)
         ELSE IF (Class == 2) THEN
            !           PRM2 type screen
            l = NMhdrw + lrow
         END IF
         IF (FTyp(i) == FTi) THEN
            IF (Ival(ind, lrow) == -999) THEN
               !              no value use "none"
               IF (FLen(i) > 4) THEN
                  !                 push 'none' to right side of field
                  j = j + FLen(i) - 4
                  k = 4
               ELSE
                  !                 just start 'none' in 1st position of field
                  k = FLen(i)
               END IF
               CALL chrchr(k, none, ZMntx1(j, l))
            ELSE
               !              put current value in field
               CALL intchr(Ival(ind, lrow), FLen(i), just, k, ZMntx1(j, l))
            END IF
         ELSE IF (FTyp(i) == FTr) THEN
            IF (abs(Rval(ind, lrow) + 999.0) < R0min) THEN
               !              no value use "none"
               IF (FLen(i) > 4) THEN
                  !                 push 'none' to right side of field
                  j = j + FLen(i) - 4
                  k = 4
               ELSE
                  !                 just start 'none' in 1st position of field
                  k = FLen(i)
               END IF
               CALL chrchr(k, none, ZMntx1(j, l))
            ELSE
               !              put current value in field
               CALL decchr(Rval(ind, lrow), FLen(i), just, k, ZMntx1(j, l))
            END IF
         ELSE IF (FTyp(i) == FTd) THEN
            IF (abs(Dval(ind, lrow) + 999.0) < D0min) THEN
               !              no value use "none"
               IF (FLen(i) > 4) THEN
                  !                 push 'none' to right side of field
                  j = j + FLen(i) - 4
                  k = 4
               ELSE
                  !                 just start 'none' in 1st position of field
                  k = FLen(i)
               END IF
               CALL chrchr(k, none, ZMntx1(j, l))
            ELSE
               !              put current value in field
               CALL dprchr(Dval(ind, lrow), FLen(i), just, k, ZMntx1(j, l))
            END IF
         ELSE IF (FTyp(i) == FTc) THEN
            IF (Cval(ind, 1, lrow)/=0 .AND. FDval(i)/=0) THEN
               !              character with valids and current value exists
               CALL zchrch(FLen(i), FDval(i), Cval(ind, 1, lrow), lmxrsl, RSpstr, ZMntx1(j, l))
            ELSE IF (FDval(i)/=0 .AND. FLen(i) >= 4) THEN
               !              character with valids, no value, use "NONE"
               k = 4
               CALL chrchr(k, none, ZMntx1(j, l))
            ELSE
               !              character with no valids, ASCII field
               CALL chrchr(FLen(i), Obuff(Lcol(i), lrow), ZMntx1(j, l))
            END IF
         END IF

      END DO
   END DO

END SUBROUTINE zflout


SUBROUTINE zfilvl(Class, Nlin, Olen, Obuff, Nrow, Inum, Rnum, Dnum, Cnum, Nflds, Lcol, Flen, Llin, &
      Ftyp, Fdval, Ccnt, Rsplen, Rspstr, Apos, Ival, Rval, Dval, Cval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  This routine fills in QRESPM arrays with the user or default values.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Class
   INTEGER, INTENT(IN) :: Nlin
   INTEGER, INTENT(IN) :: Olen
   CHARACTER(1), DIMENSION(Olen, Nlin), INTENT(INOUT) :: Obuff
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nflds
   INTEGER, INTENT(IN), DIMENSION(Nflds) :: Lcol
   INTEGER, DIMENSION(Nflds), INTENT(IN) :: Flen
   INTEGER, INTENT(IN), DIMENSION(Nflds) :: Llin
   CHARACTER(1), INTENT(IN), DIMENSION(Nflds) :: Ftyp
   INTEGER, DIMENSION(Nflds), INTENT(IN) :: Fdval
   INTEGER, DIMENSION(Nflds), INTENT(IN) :: Ccnt
   INTEGER, INTENT(IN) :: Rsplen
   CHARACTER(1), DIMENSION(Rsplen), INTENT(IN) :: Rspstr
   INTEGER, INTENT(IN), DIMENSION(Nflds) :: Apos
   INTEGER, INTENT(OUT), DIMENSION(Inum, Nrow) :: Ival
   REAL, INTENT(OUT), DIMENSION(Rnum, Nrow) :: Rval
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Dnum, Nrow) :: Dval
   INTEGER, INTENT(OUT), DIMENSION(Cnum, 3, Nrow) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CLASS  - type of screen (1- PRM1, 2- PRM2)
   !  NLIN   - number of rows of menu text
   !  OLEN   - length of output buffer strings
   !  OBUFF  - character string containing values for RVAL, IVAL and
   !  CVAL
   !  NROW   - number of data rows
   !  INUM   - number or integer responses
   !  RNUM   - number of real responses
   !  CNUM   - number of character responses
   !  DNUM   - number of double precision responses
   !  NFLDS  - number of fields
   !  IVAL   - array for integer responses
   !  RVAL   - array for real responses
   !  DVAL   - array for double precision responses
   !  CVAL   - array for information about character responses
   !  (_,1) - response sequence number
   !  (_,2) - starting position of character response in TBUFF
   !  (_,3) - length of character response
   !  LCOL   - array of starting columns of each field
   !  FLEN   - array of lengths of each field
   !  LLIN   - array of starting lines
   !  FTYP   - array of types of data in each field
   !  FDVAL  - pointers to valid responses for each field
   !  CCNT   - array of number of valid responses for each field
   !  RSPLEN - length of valid response string
   !  RSPSTR - string of valid responses for each field
   !  APOS   - array of field type counters

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, ind, j, k, l, lflen, lrow, pos

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd, zchkst

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL lftstr, wmspis

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4

   DO lrow = 1, Nrow
      !     fill in value arrays for each data row
      DO i = 1, Nflds
         j = Lcol(i)
         ind = Apos(i)
         IF (Class == 1) THEN
            !           PRM1 type
            l = Llin(i)
         ELSE IF (Class == 2) THEN
            !           PRM2 type
            l = lrow
         END IF
         lflen = lenstr(Flen(i), Obuff(j, l))
         IF (lflen > 0) THEN
            !           a string to enter
            IF (Ftyp(i) == "I") THEN
               !              integer
               IF (strfnd(lflen, Obuff(j, l), i4, cnone) == 0) THEN
                  !                 convert existing text to value
                  Ival(ind, lrow) = chrint(lflen, Obuff(j, l))
               ELSE
                  !                 current value is 'none', set to -999
                  Ival(ind, lrow) = -999
               END IF
            ELSE IF (Ftyp(i) == "R") THEN
               !              real
               IF (strfnd(lflen, Obuff(j, l), i4, cnone) == 0) THEN
                  !                 convert existing text to value
                  Rval(ind, lrow) = chrdec(lflen, Obuff(j, l))
               ELSE
                  !                 current value is 'none', set to -999.
                  Rval(ind, lrow) = -999.0
               END IF
            ELSE IF (Ftyp(i) == "D") THEN
               !              double prec
               IF (strfnd(lflen, Obuff(j, l), i4, cnone) == 0) THEN
                  !                 convert existing text to value
                  Dval(ind, lrow) = chrdpr(lflen, Obuff(j, l))
               ELSE
                  !                 current value is 'none', set to -999.
                  Dval(ind, lrow) = -999.0
               END IF
            ELSE IF (Ftyp(i) == "C" .AND. Fdval(i) > 0) THEN
               !              character, left justify response
               CALL wmspis(Fdval(i), pos, k)
               CALL lftstr(Flen(i), Obuff(j, l))
               Cval(ind, 1, lrow) = zchkst(Flen(i), Ccnt(i), Obuff(j, l), Rspstr(pos))
            END IF
         END IF

      END DO
   END DO

END SUBROUTINE zfilvl
