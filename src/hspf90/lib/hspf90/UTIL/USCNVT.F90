!

SUBROUTINE scclal
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     homes the cursor and clears the screen
   !     *** ASCII STANDARD- TESTED ON VT100 ***

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i7

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(7) :: homcls

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i7/7/

   !  + + + EXTERNALS + + +
   EXTERNAL scprst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     ESC
   homcls(1) = char(27)
   !     [
   homcls(2) = char(91)
   !     semi
   homcls(3) = char(59)
   !     H
   homcls(4) = char(72)
   homcls(5) = homcls(1)
   homcls(6) = homcls(2)
   !     J
   homcls(7) = char(74)
   CALL scprst(i7, homcls)

END SUBROUTINE scclal


SUBROUTINE scclr
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     clears the screen
   !     *** ASCII STANDARD- TESTED ON VT100 ***

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i3

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(3) :: cls

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i3/3/

   !  + + + EXTERNALS + + +
   EXTERNAL scprst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     ESC
   cls(1) = char(27)
   !     [
   cls(2) = char(91)
   !     J
   cls(3) = char(74)

   CALL scprst(i3, cls)

END SUBROUTINE scclr


SUBROUTINE sccumv(Crow, Ccol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     moves cursor to the absolute row and column specified
   !     *** ASCII STANDARD- TESTED ON VT100 ***

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Crow
   INTEGER, INTENT(IN) :: Ccol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CROW   - row to move cursor to
   !     CCOL   - column to move cursor to

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(8) :: buff
   INTEGER :: ilen, just, len

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL intchr, scprst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ilen = 2
   just = 1

   !     ESC
   buff(1) = char(27)
   !     [
   buff(2) = char(91)
   !     b(3,4) crow
   CALL intchr(Crow, ilen, just, len, buff(3))
   IF (len < 2) THEN
      buff(4) = buff(3)
      buff(3) = "0"
   END IF
   !     semi
   buff(5) = char(59)
   !     b(6,7) ccol
   CALL intchr(Ccol, ilen, just, len, buff(6))
   IF (len < 2) THEN
      buff(7) = buff(6)
      buff(6) = "0"
   END IF
   !     H
   buff(8) = char(72)

   len = 8
   CALL scprst(len, buff)

END SUBROUTINE sccumv


SUBROUTINE sccurm(Crow, Ccol)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     moves the cursor to the relative row and column specified
   !     *** ASCII STANDARD- TESTED ON VT100 ***

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Crow
   INTEGER, INTENT(IN) :: Ccol

   !  + + + ARGUMENT DEFINITIONS + + +
   !     CROW   - number of rows to move
   !     CCOL   - number of columns to move

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(10) :: buff
   INTEGER :: ilen, just, len, pos, temp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL intchr, scprst

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   ilen = 2
   just = 1
   pos = 0

   !     ESC
   buff(1) = char(27)
   !     [
   buff(2) = char(91)

   IF (Crow/=0) THEN
      !       move rows
      temp = abs(Crow)
      CALL intchr(temp, ilen, just, len, buff(3))
      IF (len < 2) THEN
         buff(4) = buff(3)
         buff(3) = "0"
      END IF
      IF (Crow < 0) THEN
         !         cursor moves up crow A
         buff(5) = char(65)
      ELSE IF (Crow > 0) THEN
         !         cursor moves down crow B
         buff(5) = char(66)
      END IF

      pos = pos + 5
   END IF

   IF (Ccol/=0) THEN
      !       move columns
      buff(pos + 1) = buff(1)
      buff(pos + 2) = buff(2)
      temp = abs(Ccol)
      CALL intchr(temp, ilen, just, len, buff(pos + 3))
      IF (len < 2) THEN
         buff(pos + 4) = buff(pos + 3)
         buff(pos + 3) = "0"
      END IF
      IF (Ccol < 0) THEN
         !         cursor moves back ccol D
         buff(pos + 5) = char(68)
      ELSE IF (Ccol > 0) THEN
         !         cursor moves forward ccol C
         buff(pos + 5) = char(67)
      END IF
      pos = pos + 5
   END IF
   IF (Crow/=0 .OR. Ccol/=0) CALL scprst(pos, buff)

END SUBROUTINE sccurm
