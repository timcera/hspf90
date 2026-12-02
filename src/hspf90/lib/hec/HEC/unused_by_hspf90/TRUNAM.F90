SUBROUTINE trunam(Cpsudo, Ctru, Cnames, Inames)

   !     ASSOCIATED WITH ROUTINE SETNAM
   !     USER SENDS TRUNAM CPSUD0 AND NAMES LIST,
   !     ROUTINE SENDS BACK CTRU (TRUE NAME)
   !     IF CTRU NOT FOUND SENDS BACK CTRU BLANK
   !     IF CPSUDO IS TRUE NAME, SENDS CTRU (=CPSUDO)
   !     FORTRAN 66 COMPATIABLE

   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN), DIMENSION(:) :: Cpsudo
   CHARACTER(1), INTENT(INOUT), DIMENSION(:) :: Ctru
   CHARACTER(1), INTENT(IN), DIMENSION(:) :: Cnames
   INTEGER, INTENT(IN), DIMENSION(-4:) :: Inames
   !
   ! Local variable declarations
   !
   INTEGER :: loct
   EXTERNAL chrblk, nserch
   !
   ! End of declarations
   !

   CALL nserch(Cpsudo, loct, Cnames, Inames)
   IF (loct > 0) THEN

      !     DID FIND A NAME, RETURN CTRU WITH TRUE NAME

      Ctru = Cnames(Inames(loct))
      RETURN
   END IF

   !     DID NOT FIND A NAME, RETURN CTRU BLANK

   CALL chrblk(Ctru)
   RETURN
END SUBROUTINE trunam
