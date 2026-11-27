SUBROUTINE intgrc(Numb, Cline, Nbeg, Nlen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Numb
   CHARACTER(*) :: Cline
   INTEGER, INTENT(IN) :: Nbeg
   INTEGER, INTENT(IN) :: Nlen
   !
   ! Local variable declarations
   !
   CHARACTER(5) :: cformt
   INTEGER :: nend
   EXTERNAL chrfil
   !
   ! End of declarations
   !

   !  PURPOSE:  TO CONVERT AN INTEGER TO A CHARACTER STRING. THIS PROVIDES
   !            A MACHINE TRANSPORTABLE ALTERNATIVE TO ENCODE.

   !  INPUTS:  NUMB - INTEGER NUMBER TO BE CONVERTED TO CHARACTER STRING
   !           NBEG - BEGINNING CHARACTER POSITION OF CLINE WHICH TO PLACE
   !                STRING
   !           NLEN - MAXIMUM NUMBER OF CHARACTERS THAT MAY BE PLACED IN ST

   !  OUTPUTS:  CLINE-  CHARACTER STRING THAT CONTAINS THE CONVERTED INTEGE
   !                  THE RESULTS WILL BE RIGHT JUSTIFIED WITH BLANK FILL.
   !                  CLINE IS SET TO ASTERICKS IF ERROR OCCURS.

   !  SUBROUTINES REFERENCED: NONE

   !     CHECK FOR ERROR CONDITION
   IF ((Nbeg > 0) .AND. (Nlen >= 0) .AND. (Nlen <= 99)) THEN

      IF (Nlen < 10) THEN
         WRITE(cformt, 99001, ERR=100) Nlen
         99001 FORMAT(i3)
      ELSE
         WRITE(cformt, 99002, ERR=100) Nlen
         99002 FORMAT(i4)
      END IF
      cformt(1:2) = "(I"
      cformt(5:5) = ")"

      nend = Nbeg + Nlen - 1
      WRITE(Cline(Nbeg:nend), cformt, ERR=100) Numb
      RETURN
   END IF

   100 IF (Nlen >= 1) CALL chrfil(Cline(Nbeg:Nbeg + Nlen - 1), "*")
END SUBROUTINE intgrc
