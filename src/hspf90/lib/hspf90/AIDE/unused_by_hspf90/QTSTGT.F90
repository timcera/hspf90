! SUBROUTINE q2seti was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2geti was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2setr was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2getr was moved from '../QTSTGT.F90'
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


! SUBROUTINE qsetd was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2setd was moved from '../QTSTGT.F90'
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


! SUBROUTINE qgetd was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2getd was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2stco was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2stct was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2sctf was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2gtco was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2gtct was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2gctf was moved from '../QTSTGT.F90'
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


! SUBROUTINE qsetfn was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2stfn was moved from '../QTSTGT.F90'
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


! SUBROUTINE qgetf was moved from '../QTSTGT.F90'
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


! SUBROUTINE q2getf was moved from '../QTSTGT.F90'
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


! SUBROUTINE qstbuf was moved from '../QTSTGT.F90'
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


! SUBROUTINE qgtbuf was moved from '../QTSTGT.F90'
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
