!

SUBROUTINE copyd(Len, Zip, X)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy the double precision array ZIP of size LEN
   !     to the double precision array X.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL(KIND=REAL64), INTENT(IN), DIMENSION(Len) :: Zip
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of arrays
   !     ZIP    - input array of size LEN
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE copyd


SUBROUTINE copyi(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy the integer array ZIP of size LEN to
   !     the integer array X.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN), DIMENSION(Len) :: Zip
   INTEGER, INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of arrays
   !     ZIP    - input array of size LEN
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE copyi


SUBROUTINE copyr(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Copy the real array ZIP of size LEN to the
   !     real array X.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN), DIMENSION(Len) :: Zip
   REAL, INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of arrays
   !     ZIP    - input array of size LEN
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE copyr


SUBROUTINE zipc(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Len
   CHARACTER(1), INTENT(IN) :: Zip
   CHARACTER(1), INTENT(OUT), DIMENSION(Len) :: X
   !
   ! End of declarations
   !

   !     Fill the character array X of size LEN with
   !     the given value ZIP.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of character array
   !     ZIP    - character to fill array
   !     X      - character array to be filled

   !     + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE zipc


SUBROUTINE zipd(Len, Zip, X)
   USE, INTRINSIC :: iso_fortran_env, ONLY: REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fill the double precision array X of size LEN
   !     with the given value ZIP.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL(KIND=REAL64), INTENT(IN) :: Zip
   REAL(KIND=REAL64), INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of array
   !     ZIP    - value to fill array
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE zipd


SUBROUTINE zipi(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fill the integer array X of size LEN with
   !     the given value ZIP.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   INTEGER, INTENT(IN) :: Zip
   INTEGER, INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of array
   !     ZIP    - value to fill array
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE zipi


SUBROUTINE zipr(Len, Zip, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fill the real array X of size LEN with the
   !     given value ZIP.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Len
   REAL, INTENT(IN) :: Zip
   REAL, INTENT(OUT), DIMENSION(Len) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     LEN    - size of array
   !     ZIP    - value to fill array
   !     X      - output array of size LEN

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   X = Zip

END SUBROUTINE zipr
