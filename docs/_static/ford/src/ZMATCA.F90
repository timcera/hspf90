SUBROUTINE zmatca(Cpath, Ibpart, Iepart, Ilpart, Ccdate, Ccprog, Lmatch)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdssca_state, ONLY: lsprog, &
         jullw, &
         jpart, &
         ilwflg, &
         int32
   USE hec_zdsscc_state, ONLY: csprog, &
         cpart
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cpath
   INTEGER, INTENT(IN), DIMENSION(6) :: Ibpart
   INTEGER, INTENT(IN), DIMENSION(6) :: Iepart
   INTEGER, INTENT(IN), DIMENSION(6) :: Ilpart
   CHARACTER(*) :: Ccdate
   CHARACTER(*), INTENT(IN) :: Ccprog
   LOGICAL, INTENT(OUT) :: Lmatch
   !
   ! Local variable declarations
   !
   INTEGER :: i, ib, ie, ierr, iplen, m
   INTEGER(KIND=INT32) :: julcc
   EXTERNAL datjul
   !
   ! End of declarations
   !

   !     See if these pathname parts match those specified by the
   !     selective catalog feature

   !     Written by Bill Charley at HEC, 1989

   !ADD C.ZDSSCA

   !ADD C.ZDSSCC

   !ADD C.ZDSSMZ

   IF (MLevel >= 12) WRITE(MUnit, 99001)
   99001 FORMAT(t8, "-----DSS---Debug:  Enter ZMATCA")
   Lmatch = .FALSE.

   DO i = 1, 6
      IF (JPart(1, i) == 1) CYCLE
      iplen = JPart(2, i)
      ib = Ibpart(i)
      ie = Iepart(i)
      SELECT CASE (JPart(1, i))
      CASE (1)
         CYCLE
      CASE (2)
      CASE (3)

         !        NAME@   - Part must start with these characters
         IF (CPart(i)(1:iplen) == Cpath(ib:ib + iplen - 1)) CYCLE
         GOTO 100
      CASE (4)

         !        @NAME   - Part must end with these characters
         IF (iplen > Ilpart(i)) GOTO 100
         IF (Cpath(ie - iplen + 1:ie) == CPart(i)(1:iplen)) CYCLE
         GOTO 100
      CASE (5)

         !        @NAME@  - Part must contain this line segment
         m = index(Cpath(ib:ie), CPart(i)(1:iplen))
         IF (m/=0) CYCLE
         GOTO 100
      CASE (6)

         !        #NAME   - Part must not be identical
         IF ((Ilpart(i)/=iplen) .OR. (CPart(i)(1:iplen)/=Cpath(ib:ie))) CYCLE
         GOTO 100
      CASE (7)

         !        #NAME@  - Part must not start with these characters
         IF (iplen > Ilpart(i)) GOTO 100
         IF (CPart(i)(1:iplen)/=Cpath(ib:ib + iplen - 1)) CYCLE
         GOTO 100
      CASE (8)

         !        #@NAME  - Part must not end with these characters
         IF (iplen > Ilpart(i)) CYCLE
         IF (Cpath(ie - iplen + 1:ie)/=CPart(i)(1:iplen)) CYCLE
         GOTO 100
      CASE (9)

         !        #@NAME@ - Part must not contain this line segment
         IF (iplen > Ilpart(i)) GOTO 100
         m = index(Cpath(ib:ie), CPart(i)(1:iplen))
         IF (m == 0) CYCLE
         GOTO 100
      END SELECT

      !        NAME    - Parts must be identical
      IF (Ilpart(i)/=iplen) GOTO 100
      IF (iplen == 0) CYCLE
      IF (CPart(i)(1:iplen)/=Cpath(ib:ie)) GOTO 100

      !     So far, this pathname matches ok.
   END DO

   !     Should we compare the last written date?
   IF (ILwflg > 0) THEN
      !     Yes.  Get the date of this record
      CALL datjul(Ccdate, julcc, ierr)
      IF (ierr/=0) GOTO 100
      IF (ILwflg == 1) THEN
         IF (julcc >= JUllw) GOTO 100
      ELSE IF (ILwflg == 2) THEN
         IF (julcc/=JUllw) GOTO 100
      ELSE IF (ILwflg == 3) THEN
         IF (julcc <= JUllw) GOTO 100
      END IF
   END IF

   !     Should we compare the name of the program that wrote this record?
   IF (LSprog) THEN
      IF (CSprog(1:6)/=Ccprog(1:6)) GOTO 100
   END IF

   !     Made it through all the tests!
   !     This pathname matches
   Lmatch = .TRUE.

   100 IF (MLevel >= 12) WRITE(MUnit, 99002) Lmatch, Cpath
   99002 FORMAT(t8, "-----DSS---Debug:  Exit ZMATCA,  Match: ", l1, /, " Pathname: ", a)
END SUBROUTINE zmatca
