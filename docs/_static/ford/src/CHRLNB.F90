SUBROUTINE chrlnb(Cline, Ilast)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*) :: Cline
   INTEGER, INTENT(OUT) :: Ilast
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: nindxr
   !
   ! End of declarations
   !

   !     FINDS THE LAST NON-BLANK CHARACTER IN CHARACTER ARRAY CLINE

   !     ILEN = LEN(CLINE)
   !     ILAST = NINDXC ( CLINE, ILEN, 1, ' ')

   Ilast = nindxr(Cline, " ")

END SUBROUTINE chrlnb
