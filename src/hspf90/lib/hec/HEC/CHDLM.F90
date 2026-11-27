SUBROUTINE chdlm(Itype, Cstrng, Ibeg, Numb, Itbl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Itype
   CHARACTER(*), INTENT(IN) :: Cstrng
   INTEGER, INTENT(IN) :: Ibeg
   INTEGER, INTENT(IN) :: Numb
   INTEGER, INTENT(INOUT), DIMENSION(-1:126) :: Itbl
   !
   ! Local variable declarations
   !
   INTEGER :: i, ich, itemp
   !
   ! End of declarations
   !

   !      CHDLM (CHANGE DELIMITERS) IS USED INTERNALLY BY
   !      SETDLM, AND SHOULD NOT BE CALLED OTHERWISE.

   !     "ZERO OUT" OLD ITYPE DELIMS (WITH ONES)

   DO i = 0, 126
      itemp = Itbl(i) / 100
      IF (itemp == Itype) Itbl(i) = 1
   END DO

   !     INSERT NEW DELIMITER VALUES

   DO i = Ibeg, Numb
      ich = ichar(Cstrng(i:i))
      !     ICH = IEB2AS (ICH)
      Itbl(ich) = Itype * 100 + i
   END DO
END SUBROUTINE chdlm
