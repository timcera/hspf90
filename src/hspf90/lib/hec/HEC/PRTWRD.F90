SUBROUTINE prtwrd(Iaddr, Nwords, Lhead)
   USE iso_fortran_env, ONLY:INT32
   IMPLICIT NONE
   !
   ! COMMON variable declarations
   !
   INTEGER, DIMENSION(8) :: IWds
   INTEGER :: NCmw, NCpw
   COMMON /words / NCmw, NCpw, IWds
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(INOUT), DIMENSION(*) :: Iaddr
   INTEGER, INTENT(IN) :: Nwords
   LOGICAL, INTENT(INOUT) :: Lhead
   !
   ! Local variable declarations
   !
   CHARACTER(32) :: cbit
   CHARACTER(8) :: chex
   CHARACTER(80) :: cline
   INTEGER :: i, itmp, iword, j, k, nbit, nbyt, nw
   LOGICAL, EXTERNAL :: lbtest
   EXTERNAL gethol
   !
   ! End of declarations
   !

   !     INTEGER*3 IADDR(*)

   cline(1:15) = "     BIT #:    "
   cline(16:61) = "31......24  23......16  15......08  07......00"

   IF (Lhead) THEN
      WRITE(*, *) " "
      !        WRITE (*,*) CLINE(1:15)//CLINE(28:61)
      WRITE(*, *) cline(1:61)
      WRITE(*, *) " "
   END IF

   ! --- IF 'NWORDS' IS LESS THAN OR EQUAL ZERO, ASSUME 'NWORDS' AS 1

   IF (Nwords <= 0) nw = 1

   ! --- IF USING INTEGER*6 ON HARRIS COMPUTER, ADJUST PARAMETERS

   !     IF ( NCPW   .EQ. 6 ) THEN
   !       NBYT = 3
   !       NW = NWORDS*2
   !     ELSE
   nbyt = NCpw
   nw = Nwords
   !     ENDIF
   nbit = nbyt * 8

   ! --- DETERMINE AND PRINT BIT SETTINGS FOR EACH ELEMENT OF THE INPUT
   ! --- ARRAY 'IADDR' FOR 'NWORDS' OF THE ARRAY

   DO iword = 1, nw

      ! --- DETERMINE IF EACH BIT IN THE INTEGER WORD 'IADDR' IS SET OR RESET

      DO i = 1, nbyt

         itmp = 0
         CALL gethol(Iaddr(iword), i, itmp)

         DO j = 1, 8

            k = i * 8 - 8 + j

            IF (lbtest(itmp, j - 1)) THEN
               cbit(k:k) = "1"
            ELSE
               cbit(k:k) = "0"
            END IF

         END DO

      END DO

      ! --- FOR EACH BYTE IN THE INTEGER WORD 'IADDR', ASSIGN ANY PRINTABLE
      ! --- ASCII CHARACTERS TO THE 'CHEX' ARRAY.

      DO i = 1, nbyt

         CALL gethol(Iaddr(iword), i, itmp)

         IF (itmp >= 32 .AND. itmp <= 126) THEN
            chex(2 * i - 1:2 * i) = char(itmp) // " "
         ELSE
            chex(2 * i - 1:2 * i) = ".."
         END IF

      END DO

      ! --- NOW PRINT OUT A BIT REPRESENTATION OF THE INTEGER WORD 'IADDR'.
      ! --- ALSO, PRINT OUT IT'S INTEGER REPRESENTATION AND PRINTABLE
      ! --- ASCII CHARACTERS.

      WRITE(*, "(1X,I11,5X,4(8A1,4X),4(1X,2A1))") Iaddr(iword), (cbit(i:i), i = nbit, 1, -1), &
            & (chex(i:i), i = 8, 1, -1)

      ! --- LOOP BACK TO TOP OF SUBROUTINE TO PRINT OUT ADDITIONAL ELEMENTS
      ! --- OF THE INPUT ARRAY 'IADDR'

   END DO

   ! --- RETURN TO THE CALLING PROGRAM

END SUBROUTINE prtwrd
