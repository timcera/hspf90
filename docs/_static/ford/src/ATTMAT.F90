SUBROUTINE attmat(Ckyary, Ckywrd, Ien, Jks, Ks, Jsub)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Jks
   CHARACTER(1), INTENT(IN), DIMENSION(Jks) :: Ckyary
   CHARACTER(*), INTENT(IN) :: Ckywrd
   INTEGER, INTENT(INOUT) :: Ien
   INTEGER, INTENT(IN) :: Ks
   INTEGER, INTENT(OUT) :: Jsub
   !
   ! Local variable declarations
   !
   INTEGER :: iln, j, jln, k, kln
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------
   !        FIND MATCHING KEYWORD, CKYARY IS ARRAY HOLDING KEYWORDS
   !        FROM THE EXECUTE LINE.  CKYWRD IS THE KEYWORD IN THE CALL
   !        TO ATTACH.
   !-----------------------------------------------------------------------

   kln = len(Ckywrd)
   jln = index(Ckywrd, " ") - 1
   IF (jln <= 0) jln = kln
   Jsub = 0

   Loop_1_1: DO k = 1, Ks
      iln = index(Ckyary(k), " ") - 1
      IF (iln <= 0) CYCLE

      IF (index(Ckywrd(1:jln), Ckyary(k)(1:iln)) == 1) THEN
         !-----------------------------------------------------------------------
         !        ABBREVIATION IS CORRECT BUT DOES THE LENGTH MATCH?
         !-----------------------------------------------------------------------
         IF (iln < Ien) CYCLE
         Jsub = k
         IF (iln == jln) EXIT Loop_1_1

         DO j = k + 1, Ks
            iln = index(Ckyary(j), " ") - 1
            IF (iln == jln) THEN
               IF (Ckyary(j)(1:iln) == Ckywrd(1:jln)) THEN
                  Jsub = j
                  EXIT Loop_1_1
               END IF
            END IF
         END DO

      END IF
   END DO Loop_1_1

END SUBROUTINE attmat
