SUBROUTINE pufbfw(Ibuff, Irow, Icol, Ncols, Nrows)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16, &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncols
   INTEGER, INTENT(IN) :: Nrows
   INTEGER(KIND=INT16), INTENT(INOUT), DIMENSION(Ncols, Nrows) :: Ibuff
   INTEGER, INTENT(IN) :: Irow
   INTEGER, INTENT(IN) :: Icol
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: ah, al, ds, eax, ebx, ecx, edi, edx, es, esi, flg
   INTEGER :: i, j, m, n, ntrup
   INTEGER(KIND=INT32), DIMENSION(9) :: intary
   EXTERNAL intrup
   !
   ! End of declarations
   !

   EQUIVALENCE(intary(1), eax)
   EQUIVALENCE(intary(2), ebx)
   EQUIVALENCE(intary(3), ecx)
   EQUIVALENCE(intary(4), edx)
   EQUIVALENCE(intary(5), ds)
   EQUIVALENCE(intary(6), es)
   EQUIVALENCE(intary(7), edi)
   EQUIVALENCE(intary(8), esi)
   EQUIVALENCE(intary(9), flg)

   n = 0

   DO i = Irow, Irow + Nrows - 1

      m = 0
      n = n + 1

      DO j = Icol, Icol + Ncols - 1

         m = m + 1

         !     CALL PUFCUR ( I, J )

         ! --- POSITION CURSOR ON SCREEN

         !     EAX = ICAT ( 2, 0 )
         !     EBX = ICAT ( 0, 0 )
         !     EDX = ICAT ( I, J )

         eax = 512
         ebx = 0
         edx = i * 256 + j

         ntrup = 16
         CALL intrup(intary, ntrup)

         !     CALL DCAT ( IBUFF(M,N), AH, AL )
         al = iand(Ibuff(m, n), 255)
         ah = iand(ishft(Ibuff(m, n), -8), 255)

         !     EAX = ICAT ( 9, AL )
         !     EBX = ICAT ( 0, AH )
         !     ECX = 1
         eax = 2304 + al
         ebx = ah
         ecx = 1
         CALL intrup(intary, 16)

      END DO
   END DO

END SUBROUTINE pufbfw
