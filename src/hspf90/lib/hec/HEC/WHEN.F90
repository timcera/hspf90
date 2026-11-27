SUBROUTINE when(Cdat, Ctim)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(10), INTENT(OUT) :: Cdat
   CHARACTER(10), INTENT(OUT) :: Ctim
   !
   ! Local variable declarations
   !
   CHARACTER(10) :: ctemp
   INTEGER :: itmp
   EXTERNAL cdatex, ctimex, remblk
   !
   ! End of declarations
   !

   !       This subroutine, when called, returns the current date and
   !  time.  The format is shown in the following example:
   !            Date: '05MAR85 '
   !            Time: '07:35:10'

   !       Output:  CDAT  (--- Date)
   !                CTIM  (--- Time)

   !     INTEGER IHOL(3)

   !---------------------------------------------------------------------
   !  The following is harris machine dependent.
   !---------------------------------------------------------------------

   !     CALL DATE (IHOL)

   !     CALL HOLCHR ( IHOL, 1, 2, CDAT, 1)
   !     CALL HOLCHR ( IHOL, 4, 3, CDAT, 3)
   !     CALL HOLCHR ( IHOL, 8, 2, CDAT, 6)

   !     CALL TIME (IHOL)

   !     CALL HOLCHR ( IHOL, 2, 8, CTIM, 1)

   !     IF FIRST CHAR OF DATE OR TIME IS BLANK, MAKE IT A ZERO
   !     IF (CDAT(1:1).EQ.' ') CDAT(1:1) = '0'
   !     IF (CTIM(1:1).EQ.' ') CTIM(1:1) = '0'

   !  These are dummy values for a non-harris or non-hp system.

   !     CDAT(1:8) = '01JAN85 '
   !     CTIM(1:8) = '12:34:56'

   Cdat = " "
   Ctim = " "
   CALL ctimex(Ctim)
   CALL cdatex(ctemp)
   CALL remblk(ctemp(1:10), Cdat, itmp)

END SUBROUTINE when
