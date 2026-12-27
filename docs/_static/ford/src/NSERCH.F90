SUBROUTINE nserch(Cnam, Loc, Cnames, Inames)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cnam
   INTEGER, INTENT(OUT) :: Loc
   CHARACTER(*), INTENT(IN), DIMENSION(*) :: Cnames
   INTEGER, INTENT(IN), DIMENSION(-4:*) :: Inames
   !
   ! Local variable declarations
   !
   INTEGER :: i, ians, ilen, kk
   !
   ! End of declarations
   !

   !     NSERCH IS USED BY SUBROUTINES TRUNAM AND SETNAM ONLY.

   ! ****  LOOKS FOR FIRST ARGUMENT IN NAMES LIST, SENDS BACK
   ! *****  LOCATION.  IF NO NAME, SENDS LOC = -1.

   kk = Inames(-4)
   ilen = len(Cnam)
   DO i = 1, kk
      ians = -1
      IF (Cnam(1:ilen) == Cnames(i)(1:ilen)) ians = 0
      IF (ians == 0) GOTO 100

   END DO
   Loc = -1
   RETURN

   100 Loc = i
END SUBROUTINE nserch
