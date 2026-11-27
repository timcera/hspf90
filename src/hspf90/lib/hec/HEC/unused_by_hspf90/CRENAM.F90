SUBROUTINE crenam(Coldnm, Cnewnm, Ierr)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Coldnm
   CHARACTER(*), INTENT(IN) :: Cnewnm
   INTEGER, INTENT(INOUT) :: Ierr
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: cnmnew, cnmold
   INTEGER :: j1, j2
   EXTERNAL chrlnb, rnamf
   !
   ! End of declarations
   !

   !     INTEGER NAME1(6),NAME2(6)

   cnmold = Coldnm
   cnmnew = Cnewnm

   !     DO 10 I = 1,6
   !       NAME1(I) = 3H
   !       NAME2(I) = 3H
   !10   CONTINUE

   !     ILEN1 = 18
   !     ILEN2 = 18
   !     J1 = LEN(COLDNM)
   !     J2 = LEN(CNEWNM)
   !     IF (J1 .LT. ILEN1) ILEN1 = J1
   !     IF (J2 .LT. ILEN2) ILEN2 = J2

   !     CALL CHRHOL(COLDNM,1,ILEN1,NAME1,1)
   !     CALL CHRHOL(CNEWNM,1,ILEN2,NAME2,1)

   !     CALL RENAME(NAME1,NAME2,IERR)

   CALL chrlnb(cnmold, j1)
   CALL chrlnb(cnmnew, j2)
   cnmold(j1 + 1:j1 + 1) = char(0)
   cnmnew(j2 + 1:j2 + 1) = char(0)

   CALL rnamf(cnmold, cnmnew, Ierr)

END SUBROUTINE crenam
