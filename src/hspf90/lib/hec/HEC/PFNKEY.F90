SUBROUTINE pfnkey(Cnkey, Cstrng, Ns)
   IMPLICIT NONE
   INCLUDE 'PLFLAG.H'
   INCLUDE 'PINT.H'
   INCLUDE 'PCHAR.H'
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(INOUT) :: Cnkey
   CHARACTER(IFUNLN), INTENT(OUT) :: Cstrng
   INTEGER, INTENT(OUT) :: Ns
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PFNKEY' ALLOWS A USER TO DIRECTLY ACCESS
   !        THE CONTENTS OF A FUNCTION KEY.  THE USER SIMPLY
   !        CALLS THE SUBROUTINE, SUPPLYING THE GIVEN KEY, AND
   !        A CHARACTER*20 VARIABLE.  PFNKEY WILL RETURN THE
   !        KEY'S RESPECTIVE FUNCTION OR A VALUE OF '0' FOR NS
   !        IF THE FUNCTION KEY COULD NOT BE FOUND.

   !ADD C.PLFLAG
   !ADD C.PINT
   !ADD C.PCHAR

   DO i = 1, NKey
      IF (Cnkey == CKey(i)) GOTO 100
   END DO
   !   ***
   !   ***
   !   ** NO MATCH
   !   ***
   Ns = 0
   RETURN
   !   ***
   !   ***
   !   ** STORE DEFINED FUNCTION IN 'CSTRNG'
   !   ***
   100 Cstrng = CFunct(i)(1:IKey(i))
   Ns = IKey(i)

END SUBROUTINE pfnkey
