SUBROUTINE xrealc(Xnumb, Cline, Nbeg, Nlen, Ndec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Xnumb
   CHARACTER(*) :: Cline
   INTEGER, INTENT(IN) :: Nbeg
   INTEGER, INTENT(IN) :: Nlen
   INTEGER, INTENT(IN) :: Ndec
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cformt
   INTEGER :: ipos, jpos, nend
   EXTERNAL chrfil
   !
   ! End of declarations
   !

   !  PURPOSE:  TO CONVERT AN REAL NUMBER TO A CHARACTER STRING. THIS
   !            PROVIDES A MACHINE TRANSPORTABLE ALTERNATIVE TO ENCODE.

   !  INPUTS:  XNUMB - REAL NUMBER TO BE CONVERTED TO CHARACTER STRING
   !           NBEG - BEGINNING CHARACTER POSITION OF CLINE WHICH TO PLACE
   !                STRING
   !           NLEN - MAXIMUM NUMBER OF CHARACTERS THAT MAY BE PLACED IN ST
   !         NDEC - NUMBER OF CHARACTERS AFTER DECIMAL POINT

   !  OUTPUTS:  CLINE-  CHARACTER STRING THAT CONTAINS THE CONVERTED REAL.
   !                  THE RESULTS WILL BE RIGHT JUSTIFIED WITH BLANK FILL.
   !                  CLINE IS SET TO ASTERICKS IF ERROR OCCURS.

   !     EXAMPLE: FOR A FORMAT OF  F12.4,  NLEN = 12, AND NDEC = 4

   !  SUBROUTINES REFERENCED: NONE

   !     CHECK FOR ERROR CONDITION
   IF ((Nbeg > 0) .AND. (Nlen >= 0) .AND. (Nlen <= 99)) THEN
      IF ((Ndec >= 0) .AND. (Ndec < Nlen)) THEN

         cformt(1:8) = "(F      "

         IF (Nlen < 10) THEN
            WRITE(cformt(3:3), 99001, ERR=100) Nlen
            99001 FORMAT(i1)
            ipos = 4
         ELSE
            WRITE(cformt(3:4), 99002, ERR=100) Nlen
            99002 FORMAT(i2)
            ipos = 5
         END IF

         cformt(ipos:ipos) = "."
         ipos = ipos + 1

         IF (Ndec < 10) THEN
            WRITE(cformt(ipos:ipos), 99003, ERR=100) Ndec
            99003 FORMAT(i1)
            ipos = ipos + 1
         ELSE
            jpos = ipos + 1
            WRITE(cformt(ipos:jpos), 99004, ERR=100) Ndec
            99004 FORMAT(i2)
            ipos = ipos + 2
         END IF

         cformt(ipos:ipos) = ")"

         nend = Nbeg + Nlen - 1
         WRITE(Cline(Nbeg:nend), cformt, ERR=100) Xnumb
         RETURN
      END IF
   END IF

   100 IF (Nlen >= 1) CALL chrfil(Cline(Nbeg:Nbeg + Nlen - 1), "*")
END SUBROUTINE xrealc
