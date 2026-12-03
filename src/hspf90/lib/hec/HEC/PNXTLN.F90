SUBROUTINE pnxtln(K, Iss, Nl, Nlx, Ml, Mlx, Clinx, Lend)
   USE hec_pscnch_state, ONLY: cscn, &
         ib
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: K
   INTEGER, INTENT(IN) :: Iss
   INTEGER, INTENT(OUT) :: Nl
   INTEGER, INTENT(INOUT) :: Nlx
   INTEGER, INTENT(OUT) :: Ml
   INTEGER, INTENT(INOUT) :: Mlx
   CHARACTER(*), INTENT(OUT) :: Clinx
   LOGICAL, INTENT(OUT) :: Lend
   !
   ! Local variable declarations
   !
   INTEGER :: i, is
   !
   ! End of declarations
   !

   !     This routine returns the next line from the translate
   !     Table or append table.

   !ADD C.PSCNCH

   IF (Nl > 0) THEN
      is = Iss + (Nlx - Nl) * IB(13, K) - 1
      Nl = Nl - 1
   ELSE IF (Ml > 0) THEN
      is = IB(1, K) + IB(9, K) + 09 + (Mlx - Ml) * IB(13, K)
      Ml = Ml - 1
   ELSE
      Lend = .TRUE.
      RETURN
   END IF
   DO i = 1, IB(13, K) - 11
      Clinx(i:i) = CScn(is + i)
   END DO
   Lend = .FALSE.
END SUBROUTINE pnxtln
