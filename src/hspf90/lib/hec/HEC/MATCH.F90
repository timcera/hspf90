SUBROUTINE match(Cstr, Ibeg, Ilen, Clist, Nlist, Nlen, Imatch)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nlist
   CHARACTER(*), INTENT(IN) :: Cstr
   INTEGER, INTENT(IN) :: Ibeg
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(*), INTENT(IN), DIMENSION(Nlist) :: Clist
   INTEGER, INTENT(INOUT) :: Nlen
   INTEGER, INTENT(OUT) :: Imatch
   !
   ! Local variable declarations
   !
   INTEGER :: i, iend
   !
   ! End of declarations
   !

   !     SEARCH FOR STRING CSTR BEGINNING AT POSITION
   !     IBEG AND ILEN CHARACTERS LONG.  IN CLIST
   !     WHICH HAS NLIST ENTRIES EACH OF SIZE NLEN.
   !     RETURN IMATCH - POSITION IN CLIST; 0 = NOT FOUND

   IF (Ilen > 0) THEN
      iend = Ibeg + Ilen - 1
      IF (Ibeg <= iend) THEN

         DO i = 1, Nlist
            IF (Cstr(Ibeg:iend) == Clist(i)(1:Ilen)) THEN
               Imatch = i
               RETURN
            END IF
         END DO
      END IF
   END IF

   Imatch = 0
END SUBROUTINE match
