SUBROUTINE setdlm(Itype, Cstrng, Ibeg, Numb, Itbl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Itype
   CHARACTER(*) :: Cstrng
   INTEGER, INTENT(INOUT) :: Ibeg
   INTEGER, INTENT(INOUT) :: Numb
   INTEGER, INTENT(OUT), DIMENSION(-1:126) :: Itbl
   !
   ! Local variable declarations
   !
   CHARACTER(6), DIMENSION(3) :: cds
   INTEGER :: i, j
   INTEGER, DIMENSION(3), SAVE :: ilist
   EXTERNAL chdlm
   !
   ! End of declarations
   !

   !      SET DELIMITERS IS USED IN CONJUNCTION WITH SUBROUTINE
   !     FINDLM, AND SETS DELIMITERS IN THREE TYPES:
   !         TYPE 1 - NORMAL DELIMS, SUCH AS A COMMA
   !         TYPE 2 - "BLANK" TYPE DELIM
   !         TYPE 3 - STRING TYPE DELIMS, ENCLOSED IN QUOTES (IGNORES
   !                  ALL DELIMS INSIDE OF STRING)
   !         SEE DOCUMENTATION FOR FURTHER EXPLAINATION

   !         ITYPE - SET DELIM TYPE 1, 2, OR 3 (AS ABOVE)
   !         CSTRNG - CHARACTER STRING CONTAINING DELIMS TO BE SET
   !         IBEG - CHAR POSITION IN CSTRNG AT WHICH TO BEGIN TO SET
   !         NUMB - NUMBER OF DELIMS TO BE SET (IN ITYPE)

   !     SETDLM WILL BE CALLED BY FINDLM TO SET DEFAULT VALUES IF
   !     NOT CALLED BY USER

   !     DEFAULT DELIMITER VALUES

   DATA ilist/6, 1, 2/

   IF (Itbl(-1)/=-7456) THEN
      DO i = 0, 126
         Itbl(i) = 1
      END DO
      Itbl(-1) = -7456
      cds(1)(1:1) = ","
      cds(1)(2:2) = "="
      cds(1)(3:3) = "/"
      cds(1)(4:4) = ">"
      cds(1)(5:5) = "("
      cds(1)(6:6) = ")"
      cds(2)(1:1) = " "
      cds(3)(1:1) = char(34)
      cds(3)(2:2) = char(39)
      !     CDS(3)(1:1) = CHAR (127)
      !     CDS(3)(2:2) = CHAR (125)
   END IF

   !     WHEN ITYPE = 0, RESET ALL DELIMS TO DEFAULT VALUES

   IF (Itype == 0) THEN
      DO j = 1, 3
         CALL chdlm(j, cds(j), 1, ilist(j), Itbl)
      END DO

      !     IF NUMB < 0, THEN SET ITYPE DELIMS TO DEFAULT VALUES

   ELSE IF (Numb < 0) THEN
      CALL chdlm(Itype, cds(Itype), 1, ilist(Itype), Itbl)
   ELSE

      !     OTHERWISE, CHANGE DELIM VALUES AS DESIRED

      CALL chdlm(Itype, Cstrng, Ibeg, Numb, Itbl)
   END IF
END SUBROUTINE setdlm
