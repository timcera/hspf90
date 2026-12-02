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


! SUBROUTINE scclr is unused by hspf90 and was moved to 'unused_by_hspf90/USCNVT.F90'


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


! SUBROUTINE sccurm is unused by hspf90 and was moved to 'unused_by_hspf90/USCNVT.F90'
