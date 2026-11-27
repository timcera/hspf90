SUBROUTINE getbin(Jwords, Nbytes, Crepr)

   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: IWRDL = 2
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT), DIMENSION(*) :: Jwords
   INTEGER, INTENT(INOUT) :: Nbytes
   CHARACTER(8), INTENT(OUT), DIMENSION(*) :: Crepr
   !
   ! Local variable declarations
   !
   CHARACTER(IWRDL) :: cvar
   INTEGER :: i, ich, j, jbytes, m, n, nw
   LOGICAL, EXTERNAL :: lbtest
   EXTERNAL holchr
   !
   ! End of declarations
   !

   !     Get the binary representation of JWORDS and place
   !     into CREPR.  CREPR must be a CHARACTER array of 8 characters
   !     in length.  NBYTES is the number of bytes to convert.

   !     PARAMETER(IWRDL=3)
   !     PARAMETER(IWRDL=4)

   !     EQUIVALENCE (IVAR,CVAR)

   nw = (Nbytes - 1) / IWRDL + 1
   jbytes = 0

   DO i = 1, nw
      !     IVAR = JWORDS(I)
      CALL holchr(Jwords(i), 1, IWRDL, cvar, 1)

      DO j = 1, IWRDL
         jbytes = jbytes + 1
         IF (jbytes > Nbytes) RETURN
         ich = ichar(cvar(j:j))

         DO n = 1, 8
            m = 8 - n
            IF (lbtest(ich, m)) THEN
               Crepr(jbytes)(n:n) = "1"
            ELSE
               Crepr(jbytes)(n:n) = "0"
            END IF
         END DO

      END DO

   END DO

END SUBROUTINE getbin
