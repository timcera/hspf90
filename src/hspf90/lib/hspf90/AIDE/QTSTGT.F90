!

SUBROUTINE qseti(Inum, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all integer fields on a
   !  1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, DIMENSION(Inum), INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to set values
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qsetib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibas = 1
   CALL qsetib(Inum, ibas, Ival)

END SUBROUTINE qseti


SUBROUTINE qsetib(Inum, Ibas, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for integer fields, starting at integer
   !  field IBAS, on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, DIMENSION(Inum), INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to set values
   !  IBAS   - base position within integer fields to begin setting values
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2stib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2stib(Inum, Ibas, nrow, Ival)

END SUBROUTINE qsetib


SUBROUTINE q2seti(Inum, Nrow, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all integer fields and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to set values
   !  NROW   - number of rows of data
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2stib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibas = 1
   CALL q2stib(Inum, ibas, Nrow, Ival)

END SUBROUTINE q2seti


SUBROUTINE q2stib(Inum, Ibas, Nrow, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for integer fields, starting at integer field IBAS,
   !  and all data rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to set values
   !  IBAS   - base position within integer fields to begin setting values
   !  NROW   - number of rows of data
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sibr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2sibr(Inum, Ibas, Nrow, brow, Ival)

END SUBROUTINE q2stib


SUBROUTINE q2sibr(Inum, Ibas, Nrow, Brow, Ival)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for integer fields, starting at integer field IBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   INTEGER, DIMENSION(Inum, Nrow), INTENT(INOUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to set values
   !  IBAS   - base position within integer fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin setting values
   !  IVAL   - array of integer values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibscnt, ibsrow, ifld, irow, lfld, llin

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL flseti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      lfld = 0
      ifld = 0
      ibscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the integer ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTi) THEN
            !           integer field found
            ifld = ifld + 1
            IF (ifld >= Ibas) THEN
               !              start setting values
               ibscnt = ibscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               CALL flseti(IDef(ifld), FLen(lfld), Ival(ibscnt, ibsrow), ZMntx1(SCol(lfld), llin))
            END IF
         END IF
         IF (lfld >= NFlds .OR. ibscnt >= Inum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2sibr


SUBROUTINE qgeti(Inum, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all integer fields on a
   !  1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, DIMENSION(Inum), INTENT(OUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to get values
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgetib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibas = 1
   CALL qgetib(Inum, ibas, Ival)

END SUBROUTINE qgeti


SUBROUTINE qgetib(Inum, Ibas, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for integer fields, starting at integer
   !  field IBAS, on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, DIMENSION(Inum), INTENT(OUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to get values
   !  IBAS   - base position within integer fields to begin getting values
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gtib(Inum, Ibas, nrow, Ival)

END SUBROUTINE qgetib


SUBROUTINE q2geti(Inum, Nrow, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all integer fields and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Inum, Nrow), INTENT(OUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to get values
   !  NROW   - number of rows of data
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtib

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibas = 1
   CALL q2gtib(Inum, ibas, Nrow, Ival)

END SUBROUTINE q2geti


SUBROUTINE q2gtib(Inum, Ibas, Nrow, Ival)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for integer fields, starting at integer field IBAS,
   !  and all data rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Inum, Nrow), INTENT(OUT) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to get values
   !  IBAS   - base position within integer fields to begin getting values
   !  NROW   - number of rows of data
   !  IVAL   - array of integer values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gibr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2gibr(Inum, Ibas, Nrow, brow, Ival)

END SUBROUTINE q2gtib


SUBROUTINE q2gibr(Inum, Ibas, Nrow, Brow, Ival)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for integer fields, starting at integer field IBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Inum
   INTEGER, INTENT(IN) :: Ibas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   INTEGER, INTENT(OUT), DIMENSION(Inum, Nrow) :: Ival

   !  + + + ARGUMENT DEFINITIONS + + +
   !  INUM   - number of integer fields for which to get values
   !  IBAS   - base position within integer fields to begin getting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  IVAL   - array of integer values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, ibscnt, ibsrow, ifld, ilen, irow, j, lfld, llin, nodat

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: crintx, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   nodat = -999

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      ifld = 0
      lfld = 0
      ibscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the integer ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTi) THEN
            !           integer field found
            ifld = ifld + 1
            IF (ifld >= Ibas) THEN
               !              start getting values
               ibscnt = ibscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               i = SCol(lfld)
               j = SCol(lfld) + FLen(lfld) - 1
               CALL zljust(ZMntxt(llin)(i:j))
               IF (strfnd(FLen(lfld), ZMntx1(i, llin), i4, cnone) > 0) THEN
                  !                 current field is 'none', set value to -999
                  Ival(ibscnt, ibsrow) = nodat
               ELSE
                  !                 convert value in text to variable
                  ilen = lenstr(FLen(lfld), ZMntx1(i, llin))
                  IF (ilen > 0) THEN
                     Ival(ibscnt, ibsrow) = crintx(ilen, ZMntx1(i, llin))
                  ELSE
                     Ival(ibscnt, ibsrow) = nodat
                  END IF
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. ibscnt >= Inum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2gibr


SUBROUTINE qsetr(Rnum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all real fields on a
   !  1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   REAL, DIMENSION(Rnum), INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to set values
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qsetrb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rbas = 1
   CALL qsetrb(Rnum, rbas, Rval)

END SUBROUTINE qsetr


SUBROUTINE qsetrb(Rnum, Rbas, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for real fields, starting at real
   !  field RBAS, on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   REAL, DIMENSION(Rnum), INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to set values
   !  RBAS   - base position within real fields to begin setting values
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2strb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2strb(Rnum, Rbas, nrow, Rval)

END SUBROUTINE qsetrb


SUBROUTINE q2setr(Rnum, Nrow, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all real fields and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Nrow
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to set values
   !  NROW   - number of rows of data
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2strb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rbas = 1
   CALL q2strb(Rnum, rbas, Nrow, Rval)

END SUBROUTINE q2setr


SUBROUTINE q2strb(Rnum, Rbas, Nrow, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for real fields, starting at real field RBAS,
   !  and all data rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   INTEGER, INTENT(IN) :: Nrow
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to set values
   !  RBAS   - base position within real fields to begin setting values
   !  NROW   - number of rows of data
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2srbr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2srbr(Rnum, Rbas, Nrow, brow, Rval)

END SUBROUTINE q2strb


SUBROUTINE q2srbr(Rnum, Rbas, Nrow, Brow, Rval)
   USE hspf_numeric_constant_state
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for real fields, starting at real field RBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   REAL, DIMENSION(Rnum, Nrow), INTENT(INOUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to set values
   !  RBAS   - base position within real fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  RVAL   - array of real values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibsrow, irow, lfld, llin, rbscnt, rfld

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL flsetr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      rfld = 0
      lfld = 0
      rbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the real ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTr) THEN
            !           real field found
            rfld = rfld + 1
            IF (rfld >= Rbas) THEN
               !              start setting values
               rbscnt = rbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               CALL flsetr(RDef(rfld), FLen(lfld), Rval(rbscnt, ibsrow), ZMntx1(SCol(lfld), llin))
            END IF
         END IF
         IF (lfld >= NFlds .OR. rbscnt >= Rnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2srbr


SUBROUTINE qgetr(Rnum, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all real fields on a
   !  1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   REAL, DIMENSION(Rnum), INTENT(OUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to get values
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgetrb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rbas = 1
   CALL qgetrb(Rnum, rbas, Rval)

END SUBROUTINE qgetr


SUBROUTINE qgetrb(Rnum, Rbas, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for real fields, starting at real
   !  field IBAS, on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   REAL, DIMENSION(Rnum), INTENT(OUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to get values
   !  RBAS   - base position within real fields to begin getting values
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtrb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gtrb(Rnum, Rbas, nrow, Rval)

END SUBROUTINE qgetrb


SUBROUTINE q2getr(Rnum, Nrow, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all real fields and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Nrow
   REAL, DIMENSION(Rnum, Nrow), INTENT(OUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to get values
   !  NROW   - number of rows of data
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtrb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rbas = 1
   CALL q2gtrb(Rnum, rbas, Nrow, Rval)

END SUBROUTINE q2getr


SUBROUTINE q2gtrb(Rnum, Rbas, Nrow, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for real fields, starting at real field RBAS,
   !  and all data rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   INTEGER, INTENT(IN) :: Nrow
   REAL, DIMENSION(Rnum, Nrow), INTENT(OUT) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to get values
   !  RBAS   - base position within real fields to begin getting values
   !  NROW   - number of rows of data
   !  RVAL   - array of real values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2grbr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2grbr(Rnum, Rbas, Nrow, brow, Rval)

END SUBROUTINE q2gtrb


SUBROUTINE q2grbr(Rnum, Rbas, Nrow, Brow, Rval)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for real fields, starting at real field RBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rnum
   INTEGER, INTENT(IN) :: Rbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   REAL, INTENT(OUT), DIMENSION(Rnum, Nrow) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RNUM   - number of real fields for which to get values
   !  RBAS   - base position within real fields to begin getting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  RVAL   - array of real values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i4, ibsrow, ilen, irow, j, lfld, llin, rbscnt, rfld
   REAL :: nodat

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   nodat = -999.0

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      rfld = 0
      lfld = 0
      rbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the integer ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTr) THEN
            !           real field found
            rfld = rfld + 1
            IF (rfld >= Rbas) THEN
               !              start getting values
               rbscnt = rbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               i = SCol(lfld)
               j = SCol(lfld) + FLen(lfld) - 1
               CALL zljust(ZMntxt(llin)(i:j))
               IF (strfnd(FLen(lfld), ZMntx1(i, llin), i4, cnone) > 0) THEN
                  !                 current value is 'none', set to -999.
                  Rval(rbscnt, ibsrow) = nodat
               ELSE
                  !                 convert value in text to variable
                  ilen = lenstr(FLen(lfld), ZMntx1(i, llin))
                  IF (ilen > 0) THEN
                     Rval(rbscnt, ibsrow) = chrdec(ilen, ZMntx1(i, llin))
                  ELSE
                     Rval(rbscnt, ibsrow) = nodat
                  END IF
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. rbscnt >= Rnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2grbr


SUBROUTINE qsetd(Dnum, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all double precision fields on a
   !  1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to set values
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qsetdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dbas = 1
   CALL qsetdb(Dnum, dbas, Dval)

END SUBROUTINE qsetd


SUBROUTINE qsetdb(Dnum, Dbas, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for double precision fields, starting at dble prec
   !  field DBAS, on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to set values
   !  DBAS   - base position within dble prec fields to begin setting values
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2stdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2stdb(Dnum, Dbas, nrow, Dval)

END SUBROUTINE qsetdb


SUBROUTINE q2setd(Dnum, Nrow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all double precision fields and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Nrow
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to set values
   !  NROW   - number of rows of data
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2stdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dbas = 1
   CALL q2stdb(Dnum, dbas, Nrow, Dval)

END SUBROUTINE q2setd


SUBROUTINE q2stdb(Dnum, Dbas, Nrow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for dble prec fields, starting at dble prec field DBAS,
   !  and all data rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   INTEGER, INTENT(IN) :: Nrow
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to set values
   !  DBAS   - base position within dble prec fields to begin setting values
   !  NROW   - number of rows of data
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sdbr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2sdbr(Dnum, Dbas, Nrow, brow, Dval)

END SUBROUTINE q2stdb


SUBROUTINE q2sdbr(Dnum, Dbas, Nrow, Brow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for dble prec fields, starting at dble prec field DBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(INOUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to set values
   !  DBAS   - base position within db. prec. fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  DVAL   - array of double precision values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   !  numeric constants

   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dbscnt, dfld, ibsrow, irow, lfld, llin

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL flsetd

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      dfld = 0
      lfld = 0
      dbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the real ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTd) THEN
            !           double precision field found
            dfld = dfld + 1
            IF (dfld >= Dbas) THEN
               !              start setting values
               dbscnt = dbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               CALL flsetd(DDef(dfld), FLen(lfld), Dval(dbscnt, ibsrow), ZMntx1(SCol(lfld), llin))
            END IF
         END IF
         IF (lfld >= NFlds .OR. dbscnt >= Dnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2sdbr


SUBROUTINE qgetd(Dnum, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all double precision fields on a
   !  1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(OUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to get values
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgetdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 1
   CALL qgetdb(Dnum, i, Dval)

END SUBROUTINE qgetd


SUBROUTINE qgetdb(Dnum, Dbas, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for double precision fields, starting at dble prec
   !  field IBAS, on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   REAL(KIND=REAL64), DIMENSION(Dnum), INTENT(OUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to get values
   !  DBAS   - base position within dble prec fields to begin getting values
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gtdb(Dnum, Dbas, nrow, Dval)

END SUBROUTINE qgetdb


SUBROUTINE q2getd(Dnum, Nrow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all double precision fields and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Nrow
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(OUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to get values
   !  NROW   - number of rows of data
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtdb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   dbas = 1
   CALL q2gtdb(Dnum, dbas, Nrow, Dval)

END SUBROUTINE q2getd


SUBROUTINE q2gtdb(Dnum, Dbas, Nrow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for dble prec fields, starting at dble prec field DBAS,
   !  and all data rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   INTEGER, INTENT(IN) :: Nrow
   REAL(KIND=REAL64), DIMENSION(Dnum, Nrow), INTENT(OUT) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to get values
   !  DBAS   - base position within dble prec fields to begin getting values
   !  NROW   - number of rows of data
   !  DVAL   - array of double precision values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gdbr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2gdbr(Dnum, Dbas, Nrow, brow, Dval)

END SUBROUTINE q2gtdb


SUBROUTINE q2gdbr(Dnum, Dbas, Nrow, Brow, Dval)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for dble prec fields, starting at dble prec field DBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dnum
   INTEGER, INTENT(IN) :: Dbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Dnum, Nrow) :: Dval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DNUM   - number of double precision fields for which to get values
   !  DBAS   - base position within db. prec. fields to begin getting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  DVAL   - array of double precision values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dbscnt, dfld, i, i4, ibsrow, ilen, irow, j, lfld, llin
   REAL(KIND=REAL64) :: nodat

   !  + + + FUNCTIONS + + +
   REAL(KIND=REAL64), EXTERNAL :: chrdpr
   INTEGER, EXTERNAL :: lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL zljust

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i4 = 4
   nodat = -999.0

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      dfld = 0
      lfld = 0
      dbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the double precision ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTd) THEN
            !           double precision field found
            dfld = dfld + 1
            IF (dfld >= Dbas) THEN
               !              start getting values
               dbscnt = dbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               i = SCol(lfld)
               j = SCol(lfld) + FLen(lfld) - 1
               CALL zljust(ZMntxt(llin)(i:j))
               IF (strfnd(FLen(lfld), ZMntx1(i, llin), i4, cnone) > 0) THEN
                  !                 current value is 'none', set to -999.
                  Dval(dbscnt, ibsrow) = nodat
               ELSE
                  !                 convert value in text to variable
                  ilen = lenstr(FLen(lfld), ZMntx1(i, llin))
                  IF (ilen > 0) THEN
                     Dval(dbscnt, ibsrow) = chrdpr(ilen, ZMntx1(i, llin))
                  ELSE
                     Dval(dbscnt, ibsrow) = nodat
                  END IF
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. dbscnt >= Dnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2gdbr


SUBROUTINE qsetco(Cnum, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all character fields with valid
   !  responses on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(INOUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qstcob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL qstcob(Cnum, cbas, Cval)

END SUBROUTINE qsetco


SUBROUTINE qstcob(Cnum, Cbas, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields w/valids, starting at character
   !  field CBAS, on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, DIMENSION(Cnum), INTENT(INOUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CBAS   - base position within character fields to begin setting values
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2scob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2scob(Cnum, Cbas, nrow, Cval)

END SUBROUTINE qstcob


SUBROUTINE q2stco(Cnum, Nrow, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all character fields w/valids and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Cnum, Nrow), INTENT(INOUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  NROW   - number of rows of data
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2scob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL q2scob(Cnum, cbas, Nrow, Cval)

END SUBROUTINE q2stco


SUBROUTINE q2scob(Cnum, Cbas, Nrow, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields w/valids,
   !  starting at character field CBAS, and all data
   !  rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Cnum, Nrow), INTENT(INOUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CBAS   - base position within character fields to begin setting values
   !  NROW   - number of rows of data
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2scox

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2scox(Cnum, Cbas, Nrow, brow, Cval)

END SUBROUTINE q2scob


SUBROUTINE q2scox(Cnum, Cbas, Nrow, Brow, Cval)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields w/valids,
   !  starting at character field CBAS and data row BROW,
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   INTEGER, INTENT(INOUT), DIMENSION(Cnum, Nrow) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CBAS   - base position within character fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin setting values
   !  CVAL   - array of character order values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibsrow, ilen, irow, lfld, llin, lmxrsl, nodat, tbscnt, tfld

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, zchrch

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nodat = -999
   !  set local version of max response buffer length to remove
   !  any chance of parameter MXRSLN being modified
   lmxrsl = MXRSLN

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      lfld = 0
      tfld = 0
      tbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the character ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTc) THEN
            !           character field found
            tfld = tfld + 1
            IF (tfld >= Cbas) THEN
               !              start setting values
               tbscnt = tbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               !               current value undefined, use default
               IF (Cval(tbscnt, ibsrow) == nodat) Cval(tbscnt, ibsrow) = CDef(tfld)
               IF (Cval(tbscnt, ibsrow)/=0 .AND. FDval(lfld)/=0) THEN
                  !                 character with valids and current value exists, put in menu
                  CALL zchrch(FLen(lfld), FDval(lfld), Cval(tbscnt, ibsrow), lmxrsl, RSpstr, &
                        & ZMntx1(SCol(lfld), llin))
               ELSE IF (FDval(lfld)/=0) THEN
                  !                 character with valids, no value, use 'none'
                  IF (FLen(lfld) < 4) THEN
                     ilen = FLen(lfld)
                  ELSE
                     ilen = 4
                  END IF
                  CALL chrchr(ilen, cnone, ZMntx1(SCol(lfld), llin))
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. tbscnt >= Cnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2scox


SUBROUTINE qsetct(Cnum, Clen, Tlen, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all character fields with no valid responses
   !  (plain text) on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   CHARACTER(1), DIMENSION(Tlen), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qstctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL qstctb(Cnum, Clen, Tlen, cbas, Ctxt)

END SUBROUTINE qsetct


SUBROUTINE qstctf(Cind, Clen, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for one character field with no valid responses
   !  (plain text) on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cind
   INTEGER, INTENT(IN) :: Clen
   CHARACTER(1), DIMENSION(Clen), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CIND   - character field number for which to set value
   !  CLEN   - length of text string for field
   !  CTXT   - character string for field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, tlen
   INTEGER, DIMENSION(1) :: lclen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qstctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lclen(1) = Clen
   tlen = Clen
   cnum = 1
   CALL qstctb(cnum, lclen, tlen, Cind, Ctxt)

END SUBROUTINE qstctf


SUBROUTINE qstctb(Cnum, Clen, Tlen, Cbas, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields with no valid responses
   !  (plain text), starting at character field CBAS,
   !  on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   CHARACTER(1), DIMENSION(Tlen), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CBAS   - base position within character fields to begin setting values
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2sctb(Cnum, Clen, Tlen, Cbas, nrow, Ctxt)

END SUBROUTINE qstctb


SUBROUTINE q2stct(Cnum, Clen, Tlen, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for all character fields with no
   !  valid responses (plain text) and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings per data row
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL q2sctb(Cnum, Clen, Tlen, cbas, Nrow, Ctxt)

END SUBROUTINE q2stct


SUBROUTINE q2sctf(Cind, Clen, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for one character field with no
   !  valid responses (plain text) and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cind
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Clen, Nrow), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CIND   - charracter field number for which to set values
   !  CLEN   - length of text string for field
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, tlen
   INTEGER, DIMENSION(1) :: lclen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cnum = 1
   lclen(1) = Clen
   tlen = Clen
   CALL q2sctb(cnum, lclen, tlen, Cind, Nrow, Ctxt)

END SUBROUTINE q2sctf


SUBROUTINE q2sctb(Cnum, Clen, Tlen, Cbas, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields with no valid
   !  responses (plain text), starting at character field CBAS,
   !  and all data rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings per data row
   !  CBAS   - base position within character fields to begin setting values
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sctx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2sctx(Cnum, Clen, Tlen, Cbas, Nrow, brow, Ctxt)

END SUBROUTINE q2sctb


SUBROUTINE q2sctx(Cnum, Clen, Tlen, Cbas, Nrow, Brow, Ctxt)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the values for character fields with no valid responses
   !  (plain text), starting at character field CBAS and data row BROW,
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN), DIMENSION(Cnum) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(IN) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CBAS   - base field within character fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin setting values
   !  CTXT   - array of character strings for each field

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cpos, ctmp, ibsrow, ilen, ipos, irow, lfld, llin, tbscnt, tfld

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zchkst

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, wmspis

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      cpos = 1
      lfld = 0
      tfld = 0
      tbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the character ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTc) THEN
            !           character field found
            tfld = tfld + 1
            IF (tfld >= Cbas) THEN
               !              start setting values
               tbscnt = tbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               !               determine position in supplied text string for this field
               IF (tbscnt > 1) cpos = cpos + Clen(tbscnt - 1)
               IF (FDval(lfld) > 0) THEN
                  !                 field has valid values, see if supplied text is one of them
                  CALL wmspis(FDval(lfld), ipos, ilen)
                  ctmp = zchkst(FLen(lfld), CCnt(lfld), Ctxt(cpos, ibsrow), RSpstr(ipos))
               ELSE
                  !                 put supplied text in screen text
                  ctmp = 1
               END IF
               IF (ctmp > 0) THEN
                  !                 put supplied text in screen text
                  IF (Clen(tbscnt) > FLen(lfld)) THEN
                     !                    not enough room in field for supplied text, truncate
                     ilen = FLen(lfld)
                  ELSE
                     ilen = Clen(tbscnt)
                  END IF
                  CALL chrchr(ilen, Ctxt(cpos, ibsrow), ZMntx1(SCol(lfld), llin))
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. tbscnt >= Cnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2sctx


SUBROUTINE qgetco(Cnum, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all character fields with valid
   !  responses on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgtcob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL qgtcob(Cnum, cbas, Cval)

END SUBROUTINE qgetco


SUBROUTINE qgtcob(Cnum, Cbas, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields w/valids, starting at character
   !  field CBAS, on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, DIMENSION(Cnum), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CBAS   - base position within character fields to begin getting values
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gcob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gcob(Cnum, Cbas, nrow, Cval)

END SUBROUTINE qgtcob


SUBROUTINE q2gtco(Cnum, Nrow, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all character fields w/valids and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Cnum, Nrow), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  NROW   - number of rows of data
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gcob

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL q2gcob(Cnum, cbas, Nrow, Cval)

END SUBROUTINE q2gtco


SUBROUTINE q2gcob(Cnum, Cbas, Nrow, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields w/valids,
   !  starting at character field CBAS, and all data
   !  rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Cnum, Nrow), INTENT(OUT) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CBAS   - base position within character fields to begin getting values
   !  NROW   - number of rows of data
   !  CVAL   - array of character order values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gcox

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2gcox(Cnum, Cbas, Nrow, brow, Cval)

END SUBROUTINE q2gcob


SUBROUTINE q2gcox(Cnum, Cbas, Nrow, Brow, Cval)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields w/valids,
   !  starting at character field CBAS and data row BROW,
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   INTEGER, INTENT(OUT), DIMENSION(Cnum, Nrow) :: Cval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CBAS   - base position within character fields to begin getting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting values
   !  CVAL   - array of character order values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ibsrow, ilen, ipos, irow, lfld, llin, tbscnt, tfld

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zchkst

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL lftstr, wmspis

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      lfld = 0
      tfld = 0
      tbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the character ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTc) THEN
            !           character field found
            tfld = tfld + 1
            IF (tfld >= Cbas) THEN
               !              start getting values
               tbscnt = tbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               IF (FDval(lfld) > 0) THEN
                  !                 character with valids and current value exists
                  CALL wmspis(FDval(lfld), ipos, ilen)
                  CALL lftstr(FLen(lfld), ZMntx1(SCol(lfld), llin))
                  Cval(tbscnt, ibsrow) = zchkst(FLen(lfld), CCnt(lfld), ZMntx1(SCol(lfld), llin), &
                        & RSpstr(ipos))
               ELSE
                  !                 character without valids, no order value
                  Cval(tbscnt, ibsrow) = 0
               END IF
            END IF
         END IF
         IF (lfld >= NFlds .OR. tbscnt >= Cnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2gcox


SUBROUTINE qgetct(Cnum, Clen, Tlen, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all character fields with no valid responses
   !  (plain text) on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   CHARACTER(1), DIMENSION(Tlen), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgtctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 1
   CALL qgtctb(Cnum, Clen, Tlen, i, Ctxt)

END SUBROUTINE qgetct


SUBROUTINE qgtctf(Cind, Clen, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for one character field with no valid responses
   !  (plain text) on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cind
   INTEGER, INTENT(IN) :: Clen
   CHARACTER(1), DIMENSION(Clen), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CIND   - character field number for which to get value
   !  CLEN   - length of text string for field
   !  CTXT   - character string for field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, tlen
   INTEGER, DIMENSION(1) :: lclen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgtctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   lclen(1) = Clen
   tlen = Clen
   cnum = 1
   CALL qgtctb(cnum, lclen, tlen, Cind, Ctxt)

END SUBROUTINE qgtctf


SUBROUTINE qgtctb(Cnum, Clen, Tlen, Cbas, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields with no valid responses
   !  (plain text), starting at character field CBAS,
   !  on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   CHARACTER(1), DIMENSION(Tlen), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CBAS   - base position within character fields to begin getting values
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gctb(Cnum, Clen, Tlen, Cbas, nrow, Ctxt)

END SUBROUTINE qgtctb


SUBROUTINE q2gtct(Cnum, Clen, Tlen, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for all character fields with no
   !  valid responses (plain text) and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings per data row
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cbas = 1
   CALL q2gctb(Cnum, Clen, Tlen, cbas, Nrow, Ctxt)

END SUBROUTINE q2gtct


SUBROUTINE q2gctf(Cind, Clen, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for one character field with no
   !  valid responses (plain text) and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cind
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Clen, Nrow), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CIND   - charracter field number for which to get values
   !  CLEN   - length of text string for field
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cnum, tlen
   INTEGER, DIMENSION(1) :: lclen

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gctb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   cnum = 1
   lclen(1) = Clen
   tlen = Clen
   CALL q2gctb(cnum, lclen, tlen, Cind, Nrow, Ctxt)

END SUBROUTINE q2gctf


SUBROUTINE q2gctb(Cnum, Clen, Tlen, Cbas, Nrow, Ctxt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields with no valid
   !  responses (plain text), starting at character field CBAS,
   !  and all data rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to get values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings per data row
   !  CBAS   - base position within character fields to begin getting values
   !  NROW   - number of rows of data
   !  CTXT   - array of character strings for each field

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gctx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2gctx(Cnum, Clen, Tlen, Cbas, Nrow, brow, Ctxt)

END SUBROUTINE q2gctb


SUBROUTINE q2gctx(Cnum, Clen, Tlen, Cbas, Nrow, Brow, Ctxt)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the values for character fields with no valid responses
   !  (plain text), starting at character field CBAS and data row BROW,
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, DIMENSION(Cnum), INTENT(IN) :: Clen
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Cbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(OUT) :: Ctxt

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CNUM   - number of character fields for which to set values
   !  CLEN   - array of lengths of text strings for each field
   !  TLEN   - total length of character strings (sum of CLEN array)
   !  CBAS   - base field within character fields to begin setting values
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin setting values
   !  CTXT   - array of character strings for each field

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cpos, ibsrow, irow, lfld, llin, tbscnt, tfld

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      cpos = 1
      lfld = 0
      tfld = 0
      tbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the character ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTc) THEN
            !           character field found
            tfld = tfld + 1
            IF (tfld >= Cbas) THEN
               !              start getting values
               tbscnt = tbscnt + 1
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               !               determine position in supplied text string for this field
               IF (tbscnt > 1) cpos = cpos + Clen(tbscnt - 1)
               CALL chrchr(Clen(tbscnt), ZMntx1(SCol(lfld), llin), Ctxt(cpos, ibsrow))
            END IF
         END IF
         IF (lfld >= NFlds .OR. tbscnt >= Cnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2gctx


SUBROUTINE qsetop(Opcnt, Oplen, Mxsel, Mnsel, Opval)
   USE hspf_option_field_state, ONLY: &
         opset, &
         opstno, &
         opmxsl, &
         opmnsl, &
         opsval, &
         cursel
   USE hspf_hidden_field_state, ONLY: &
         numhid, &
         hidval, &
         hidtfl, &
         hidflg
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set common block parameters for option type data fields
   !  based on supplied arguments.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Opcnt
   INTEGER, INTENT(IN) :: Oplen
   INTEGER, INTENT(IN), DIMENSION(Opcnt) :: Mxsel
   INTEGER, INTENT(IN), DIMENSION(Opcnt) :: Mnsel
   INTEGER, INTENT(IN), DIMENSION(Oplen) :: Opval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OPCNT  - number of sets of options on screen
   !  OPLEN  - total number of options which may be selected from screen
   !  MXSEL  - maximum number of options which may be selected per set
   !  MNSEL  - minimum number of options which may be selected per set
   !  OPVAL  - array of order numbers, within sets, of selected fields

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ipos, j, lfld, lval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL zipi

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  init array of option fields selected to all fields OFF
   i = 0
   CALL zipi(Oplen, i, OPsval)

   !  set common parameters based on supplied arguments
   DO i = 1, Opcnt
      !     fill in min/max selections per set
      IF (Mnsel(i) >= 0 .AND. Mnsel(i) <= Mxsel(i)) THEN
         !        reasonable value
         OPmnsl(i) = Mnsel(i)
      ELSE
         !        bogus value, set to default of 1
         OPmnsl(i) = 1
      END IF
      IF (Mxsel(i) > 0 .AND. Mxsel(i) >= Mnsel(i)) THEN
         !        reasonable value
         OPmxsl(i) = Mxsel(i)
      ELSE
         !        bogus value, set to default of 1
         OPmxsl(i) = 1
      END IF
      !     init number of selections for this set
      CUrsel(i) = 0
      !     determine position within OPVAL array
      ipos = 0
      !     also determine number of fields offset
      IF (i > 1) THEN
         !        determine offsets
         DO j = 1, i - 1
            ipos = ipos + OPmxsl(j)
         END DO
      END IF
      DO j = 1, Mxsel(i)
         !        fill in supplied initial values
         ipos = ipos + 1
         IF (Opval(ipos) > 0) THEN
            !           value supplied
            OPsval(ipos) = Opval(ipos)
            !           increment number of options selected for this set
            CUrsel(i) = CUrsel(i) + 1
            !           which field does this correspond to
            lfld = 0
            Loop_3_1: DO
               lfld = lfld + 1
               IF (OPset(lfld) == i .AND. OPstno(lfld) == OPsval(ipos)) THEN
                  !                 this is the field, set screen text appropriately
                  ZMntx1(SCol(lfld), FLin(lfld)) = "X"
                  lfld = NFlds + 1
               END IF
               IF (lfld >= NFlds) EXIT Loop_3_1
            END DO Loop_3_1
         END IF
      END DO
   END DO
   !  check for any hidden fields
   IF (NUmhid > 0) THEN
      !     some hidden fields exist
      DO i = 1, NUmhid
         !        see if value of 'trigger' field makes target field be hidden
         ipos = 0
         IF (OPset(HIdtfl(i)) > 1) THEN
            !           determine offset within option selected array
            DO j = 1, OPset(HIdtfl(i)) - 1
               ipos = ipos + OPmxsl(j)
            END DO
         END IF
         !        look through option selected array to see if field is on or off
         lval = 0
         DO j = 1, OPmxsl(OPset(HIdtfl(i)))
            !             this field is on
            IF (OPsval(j + ipos) == OPstno(HIdtfl(i))) lval = 1
         END DO
         IF (HIdval(i) == lval) THEN
            !           set flag to indicate hide is active for this field
            HIdflg(i) = 1
         ELSE
            !           hide not active
            HIdflg(i) = 0
         END IF
      END DO
   END IF

END SUBROUTINE qsetop


SUBROUTINE qgetop(Oplen, Opval)
   USE hspf_option_field_state, ONLY: &
         opsval
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get options selected array values from common and
   !  return values in supplied argument array.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Oplen
   INTEGER, INTENT(OUT), DIMENSION(Oplen) :: Opval

   !  + + + ARGUMENT DEFINITIONS + + +
   !  OPLEN  - total number of options which may be selected from screen
   !  OPVAL  - array of order numbers, within sets, of selected fields

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  put common values of options selected array into output argument
   DO i = 1, Oplen
      Opval(i) = OPsval(i)
   END DO

END SUBROUTINE qgetop


SUBROUTINE flseti(Idef, Flen, Ival, Fldstr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a current and default value for an integer data field,
   !  determine the appropriate initial value and fill in the data
   !  field text string.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Idef
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(INOUT) :: Ival
   CHARACTER(1), DIMENSION(Flen), INTENT(OUT) :: Fldstr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  IDEF   - default value for field
   !  FLEN   - length of data file
   !  IVAL   - data field numberic value
   !  FLDSTR - data field text string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, ipos, j, just, nodat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, intchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nodat = -999
   just = 0

   !       current value undefined, set to default
   IF (Ival == nodat) Ival = Idef
   IF (Ival == nodat) THEN
      !     no value use "none"
      IF (Flen > 4) THEN
         !        push 'none' to right side of field
         ipos = Flen - 3
         ilen = 4
      ELSE
         !        just start 'none' in 1st position of field
         ipos = 1
         ilen = Flen
      END IF
      CALL chrchr(ilen, cnone, Fldstr(ipos))
   ELSE
      !     put current value in text
      CALL intchr(Ival, Flen, just, j, Fldstr)
   END IF

END SUBROUTINE flseti


SUBROUTINE flsetr(Rdef, Flen, Rval, Fldstr)
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a current and default value for an real data field,
   !  determine the appropriate initial value and fill in the data
   !  field text string.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Rdef
   INTEGER, INTENT(INOUT) :: Flen
   REAL, INTENT(INOUT) :: Rval
   CHARACTER(1), DIMENSION(Flen), INTENT(OUT) :: Fldstr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  RDEF   - default value for field
   !  FLEN   - length of data file
   !  RVAL   - data field numberic value
   !  FLDSTR - data field text string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, ipos, j, just
   REAL :: nodat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, decchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nodat = -999.0
   just = 0

   !       current value undefined, set to default
   IF (abs(Rval - nodat) < R0min) Rval = Rdef
   IF (abs(Rval - nodat) < R0min) THEN
      !     no value use "none"
      IF (Flen > 4) THEN
         !        push 'none' to right side of field
         ipos = Flen - 3
         ilen = 4
      ELSE
         !        just start 'none' in 1st position of field
         ipos = 1
         ilen = Flen
      END IF
      CALL chrchr(ilen, cnone, Fldstr(ipos))
   ELSE
      !     put current value in text
      CALL decchr(Rval, Flen, just, j, Fldstr)
   END IF

END SUBROUTINE flsetr


SUBROUTINE flsetd(Ddef, Flen, Dval, Fldstr)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   USE hspf_numeric_constant_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a current and default value for an double precision data field,
   !  determine the appropriate initial value and fill in the data
   !  field text string.

   !  + + + DUMMY ARGUMENTS + + +
   REAL(KIND=REAL64), INTENT(IN) :: Ddef
   INTEGER, INTENT(INOUT) :: Flen
   REAL(KIND=REAL64), INTENT(INOUT) :: Dval
   CHARACTER(1), DIMENSION(Flen), INTENT(OUT) :: Fldstr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  DDEF   - default value for field
   !  FLEN   - length of data file
   !  DVAL   - data field numberic value
   !  FLDSTR - data field text string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, ipos, j, just
   REAL(KIND=REAL64) :: nodat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, dprchr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nodat = -999.0
   just = 0

   !       current value undefined, set to default
   IF (abs(Dval - nodat) < D0min) Dval = Ddef
   IF (abs(Dval - nodat) < D0min) THEN
      !     no value use "none"
      IF (Flen > 4) THEN
         !        push 'none' to right side of field
         ipos = Flen - 3
         ilen = 4
      ELSE
         !        just start 'none' in 1st position of field
         ipos = 1
         ilen = Flen
      END IF
      CALL chrchr(ilen, cnone, Fldstr(ipos))
   ELSE
      !     put current value in text
      CALL dprchr(Dval, Flen, just, j, Fldstr)
   END IF

END SUBROUTINE flsetd


SUBROUTINE flsetc(Cdef, Flen, Fdval, Lmxrsl, Rspstr, Cval, Fldstr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Given a current and default value for a character data field
   !  with valid responses, determine the appropriate initial value
   !  and fill in the data field text string.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Cdef
   INTEGER, INTENT(IN) :: Flen
   INTEGER, INTENT(IN) :: Fdval
   INTEGER, INTENT(IN) :: Lmxrsl
   CHARACTER(1), DIMENSION(Lmxrsl), INTENT(IN) :: Rspstr
   INTEGER, INTENT(INOUT) :: Cval
   CHARACTER(1), DIMENSION(Flen), INTENT(INOUT) :: Fldstr

   !  + + + ARGUMENT DEFINITIONS + + +
   !  CDEF   - default response value for field
   !  FLEN   - length of data field
   !  FDVAL  - pointer to valid character responses
   !  LMXRSL - max length of character response buffer
   !  RSPSTR - character array containing valid responses
   !  CVAL   - data field response order value
   !  FLDSTR - data field text string

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(4), SAVE :: cnone

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ilen, nodat

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnone/"n", "o", "n", "e"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, zchrch

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nodat = -999

   !       current value undefined, use default
   IF (Cval == nodat) Cval = Cdef
   IF (Cval > 0) THEN
      !     value exists, put in screen text
      CALL zchrch(Flen, Fdval, Cval, Lmxrsl, Rspstr, Fldstr)
   ELSE
      !     no value, use 'none'
      IF (Flen < 4) THEN
         ilen = Flen
      ELSE
         ilen = 4
      END IF
      CALL chrchr(ilen, cnone, Fldstr)
   END IF

END SUBROUTINE flsetc


SUBROUTINE qsetfn(Fnum, Flname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the file names for all file type data fields on a
   !  1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   CHARACTER(64), DIMENSION(Fnum), INTENT(IN) :: Flname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to set file names
   !  FLNAME - array of file names

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qstfnb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fbas = 1
   CALL qstfnb(Fnum, fbas, Flname)

END SUBROUTINE qsetfn


SUBROUTINE qstfnb(Fnum, Fbas, Flname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the file names for file type data fields, starting at file
   !  field FBAS, on a 1-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   CHARACTER(64), DIMENSION(Fnum), INTENT(IN) :: Flname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to set file names
   !  FBAS   - base position within file fields to begin setting file names
   !  FLNAME - array of file names

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sfnb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2sfnb(Fnum, Fbas, nrow, Flname)

END SUBROUTINE qstfnb


SUBROUTINE q2stfn(Fnum, Nrow, Flname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the file names for all file fields and all data rows
   !  on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(64), DIMENSION(Fnum, Nrow), INTENT(IN) :: Flname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to set file names
   !  NROW   - number of rows of data
   !  FLNAME - array of file names

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sfnb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fbas = 1
   CALL q2sfnb(Fnum, fbas, Nrow, Flname)

END SUBROUTINE q2stfn


SUBROUTINE q2sfnb(Fnum, Fbas, Nrow, Flname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the file names for file fields, starting at file field FBAS,
   !  and all data rows on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(64), DIMENSION(Fnum, Nrow), INTENT(IN) :: Flname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to set file names
   !  FBAS   - base position within file fields to begin setting file names
   !  NROW   - number of rows of data
   !  FLNAME - array of file names

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2sfnx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2sfnx(Fnum, Fbas, Nrow, brow, Flname)

END SUBROUTINE q2sfnb


SUBROUTINE q2sfnx(Fnum, Fbas, Nrow, Brow, Flname)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the file names for file fields, starting at file field FBAS
   !  and data row BROW, on a 2-dimensional data screen prior to editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   CHARACTER(64), DIMENSION(Fnum, Nrow), INTENT(IN) :: Flname

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to set file names
   !  FBAS   - base position within file fields to begin setting file names
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin setting file names
   !  FLNAME - array of file names

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbscnt, ffld, ibsrow, ilen, irow, lfld, llin

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      ffld = 0
      lfld = 0
      fbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the file ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTf) THEN
            !           file field found
            ffld = ffld + 1
            IF (ffld >= Fbas) THEN
               !              start setting file names
               IF (ZDtyp == 3) THEN
                  !                 PRM1 type
                  llin = FLin(lfld)
               ELSE IF (ZDtyp == 4) THEN
                  !                 PRM2 type
                  llin = NMhdrw + irow
               END IF
               fbscnt = fbscnt + 1
               !              put supplied text in screen text
               IF (zlntxt(Flname(fbscnt, ibsrow)) > FLen(lfld)) THEN
                  !                 not enough room in field for supplied text, truncate
                  ilen = FLen(lfld)
               ELSE
                  ilen = zlntxt(Flname(fbscnt, ibsrow))
               END IF
               ZMntxt(llin)(SCol(lfld):SCol(lfld) + ilen - 1) = Flname(fbscnt, ibsrow)(1:ilen)
            END IF
         END IF
         IF (lfld >= NFlds .OR. fbscnt >= Fnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2sfnx


SUBROUTINE qgetf(Fnum, Filun)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the unit numbers for all file type data fields on a
   !  1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, DIMENSION(Fnum), INTENT(OUT) :: Filun

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to get unit numbers
   !  FILUN  - array of file unit numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgetfb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fbas = 1
   CALL qgetfb(Fnum, fbas, Filun)

END SUBROUTINE qgetf


SUBROUTINE qgetfb(Fnum, Fbas, Filun)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the unit numbers for file type data fields, starting at file
   !  field FBAS, on a 1-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   INTEGER, DIMENSION(Fnum), INTENT(OUT) :: Filun

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to get unit numbers
   !  FBAS   - base position within file fields to begin getting unit numbers
   !  FILUN  - array of file unit numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nrow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtfb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nrow = 1
   CALL q2gtfb(Fnum, Fbas, nrow, Filun)

END SUBROUTINE qgetfb


SUBROUTINE q2getf(Fnum, Nrow, Filun)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the unit numbers for all file fields and all data rows
   !  on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Fnum, Nrow), INTENT(OUT) :: Filun

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to unit numbers
   !  NROW   - number of rows of data
   !  FILUN  - array of file unit numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbas

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gtfb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fbas = 1
   CALL q2gtfb(Fnum, fbas, Nrow, Filun)

END SUBROUTINE q2getf


SUBROUTINE q2gtfb(Fnum, Fbas, Nrow, Filun)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the unit numbers for file fields, starting at file field FBAS,
   !  and all data rows on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, DIMENSION(Fnum, Nrow), INTENT(OUT) :: Filun

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to get unit numbers
   !  FBAS   - base position within file fields to begin getting unit numbers
   !  NROW   - number of rows of data
   !  FILUN  - array of file unit numbers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL q2gfbr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL q2gfbr(Fnum, Fbas, Nrow, brow, Filun)

END SUBROUTINE q2gtfb


SUBROUTINE q2gfbr(Fnum, Fbas, Nrow, Brow, Filun)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the unit numbers for file fields, starting at file field FBAS
   !  and data row BROW, on a 2-dimensional data screen after editing.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Fnum
   INTEGER, INTENT(IN) :: Fbas
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   INTEGER, INTENT(OUT), DIMENSION(Fnum, Nrow) :: Filun

   !  + + + ARGUMENT DEFINITIONS + + +
   !  FNUM   - number of file fields for which to get unit numbers
   !  FBAS   - base position within file fields to begin getting unit numbers
   !  NROW   - number of rows of data
   !  BROW   - base row within data rows to begin getting unit numbers
   !  FILUN  - array of file unit numbers

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fbscnt, ffld, ibsrow, irow, lfld

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      ffld = 0
      lfld = 0
      fbscnt = 0
      ibsrow = ibsrow + 1
      Loop_2_1: DO
         !        need to look through all fields to find the file ones
         lfld = lfld + 1
         IF (FTyp(lfld) == FTf) THEN
            !           file field found
            ffld = ffld + 1
            IF (ffld >= Fbas) THEN
               !              start getting unit numbers
               fbscnt = fbscnt + 1
               Filun(fbscnt, ibsrow) = ZFilun(ffld)
               !              write (99,*) 'QGETF, assign ZFILUN',ZFILUN(FFLD),
               !              $                    ' FFLD=',FFLD
            END IF
         END IF
         IF (lfld >= NFlds .OR. fbscnt >= Fnum) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

END SUBROUTINE q2gfbr


SUBROUTINE qstbuf(Tlen, Nrow, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the initial values for all fields on a 1 or 2-dimensional
   !  screen in all data rows using a text buffer which contains
   !  the values.  For 2-dimensional screens, values in the buffer
   !  are assumed to be positioned at the starting column for each
   !  field.  For 1-dimensional screens, values are assumed to be
   !  packed together based on field widths.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(IN) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TLEN   - length of text buffer rows
   !  NROW   - number of data rows being set
   !  TBUFF  - character array containing field values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qstbfb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL qstbfb(Tlen, Nrow, brow, Tbuff)

END SUBROUTINE qstbuf


SUBROUTINE qstbfb(Tlen, Nrow, Brow, Tbuff)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Set the initial values for all fields on a 1 or 2-dimensional
   !  screen in data rows BROW to BROW+NROW-1 using a text buffer
   !  which contains the values.  For 2-dimensional screens, values
   !  in the buffer are assumed to be positioned at the starting
   !  column for each field.  For 1-dimensional screens, values are
   !  assumed to be packed together based on field widths.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(IN) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TLEN   - length of text buffer rows
   !  NROW   - number of data rows being set
   !  BROW   - starting row on screen to begin setting values
   !  TBUFF  - character array containing field values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ctmp, dfld, i, ibsrow, ifld, irow, itmp, j, l, lflen, lmxrsl, rfld, tfld
   REAL(KIND=REAL64) :: dtmp
   REAL :: rtmp

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, flsetc, flsetd, flseti, flsetr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  set local version of max response buffer length to remove
   !  any chance of parameter MXRSLN being modified
   lmxrsl = MXRSLN

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      ibsrow = ibsrow + 1
      ifld = 0
      rfld = 0
      dfld = 0
      tfld = 0
      j = 1
      DO i = 1, NFlds
         IF (ZDtyp == 3) THEN
            !           PRM1 type
            !             determine next field start position
            IF (i > 1) j = j + FLen(i - 1)
            l = FLin(i)
         ELSE IF (ZDtyp == 4) THEN
            !           PRM2 type
            j = SCol(i)
            l = NMhdrw + irow
         END IF
         lflen = lenstr(FLen(i), Tbuff(j, ibsrow))
         IF (lflen > 0) THEN
            !           a string in this field to put in screen text
            CALL chrchr(FLen(i), Tbuff(j, ibsrow), ZMntx1(SCol(i), l))
            !           use default
         ELSE IF (FTyp(i) == FTi) THEN
            !           integer field
            itmp = -999
            ifld = APos(i)
            CALL flseti(IDef(ifld), FLen(i), itmp, ZMntx1(SCol(i), l))
         ELSE IF (FTyp(i) == FTr) THEN
            !           real field
            rtmp = -999.0
            rfld = APos(i)
            CALL flsetr(RDef(rfld), FLen(i), rtmp, ZMntx1(SCol(i), l))
         ELSE IF (FTyp(i) == FTd) THEN
            !           double precision field
            dtmp = -999.0
            dfld = APos(i)
            CALL flsetd(DDef(dfld), FLen(i), dtmp, ZMntx1(SCol(i), l))
         ELSE IF (FTyp(i) == FTc .AND. FDval(i) > 0) THEN
            !           character field with valid responses
            ctmp = -999
            tfld = APos(i)
            CALL flsetc(CDef(tfld), FLen(i), FDval(i), lmxrsl, RSpstr, ctmp, ZMntx1(SCol(i), l))
         END IF
      END DO
   END DO

END SUBROUTINE qstbfb


SUBROUTINE qgtbuf(Tlen, Nrow, Tbuff)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the edited values for all fields on a 1 or 2-dimensional
   !  screen in all data rows using a text buffer which contains
   !  the values.  For 2-dimensional screens, values in the buffer
   !  are assumed to be positioned at the starting column for each
   !  field.  For 1-dimensional screens, values are assumed to be
   !  packed together based on field widths.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TLEN   - length of text buffer rows
   !  NROW   - number of data rows being retrieved
   !  TBUFF  - character array containing field values

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: brow

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qgtbfb

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   brow = 1
   CALL qgtbfb(Tlen, Nrow, brow, Tbuff)

END SUBROUTINE qgtbuf


SUBROUTINE qgtbfb(Tlen, Nrow, Brow, Tbuff)
   USE hspf_screen_field_state
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Get the edited values for all fields on a 1 or 2-dimensional
   !  screen in data rows BROW to BROW+NROW-1 using a text buffer
   !  which contains the values.  For 2-dimensional screens, values
   !  in the buffer are assumed to be positioned at the starting
   !  column for each field.  For 1-dimensional screens, values are
   !  assumed to be packed together based on field widths.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tlen
   INTEGER, INTENT(IN) :: Nrow
   INTEGER, INTENT(IN) :: Brow
   CHARACTER(1), DIMENSION(Tlen, Nrow), INTENT(INOUT) :: Tbuff

   !  + + + ARGUMENT DEFINITIONS + + +
   !  TLEN   - length of text buffer rows
   !  NROW   - number of data rows being retrieved
   !  BROW   - starting row on screen to begin getting values
   !  TBUFF  - character array containing field values

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMXFLD.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, ibsrow, irow, j, l, lflen

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   CALL zipc(Tlen * Nrow, BLnk, Tbuff)

   ibsrow = 0
   DO irow = Brow, Brow + Nrow - 1
      !     loop through specified data rows
      ibsrow = ibsrow + 1
      j = 1
      DO i = 1, NFlds
         IF (ZDtyp == 3) THEN
            !           PRM1 type
            !             determine next field start position
            IF (i > 1) j = j + FLen(i - 1)
            l = FLin(i)
         ELSE IF (ZDtyp == 4) THEN
            !           PRM2 type
            j = SCol(i)
            l = NMhdrw + irow
         END IF
         lflen = lenstr(FLen(i), ZMntx1(SCol(i), l))
         !           a string in this field to get from screen text
         IF (lflen > 0) CALL chrchr(FLen(i), ZMntx1(SCol(i), l), Tbuff(j, ibsrow))
      END DO
   END DO

END SUBROUTINE qgtbfb
