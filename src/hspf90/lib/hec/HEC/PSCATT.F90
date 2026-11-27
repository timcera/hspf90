SUBROUTINE pscatt(Catt, Cscn, Isatt, Iline, Nline, Iofset, Ipstat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(INOUT) :: Catt
   CHARACTER(1), INTENT(IN), DIMENSION(*) :: Cscn
   INTEGER, INTENT(IN) :: Isatt
   INTEGER, INTENT(IN) :: Iline
   INTEGER, INTENT(IN) :: Nline
   INTEGER, INTENT(IN) :: Iofset
   INTEGER, INTENT(OUT) :: Ipstat
   !
   ! Local variable declarations
   !
   CHARACTER(2) :: ctmp
   INTEGER :: i, iatt, is, k
   EXTERNAL vatt
   !
   ! End of declarations
   !

   !------
   !------ Get the meaning of an attribute character and send it
   !------ to the terminal.  Note most attributes are cumulative
   !------ in affect so set to 00 if necessary!! Ignore undefines
   !------

   !------
   !     WRITE(3,*) 'IS,IL,NL ',ISATT, ILINE, NLINE,IOFSET
   !     WRITE(3,*) CATT,CSCN(ISATT),CSCN(ISATT+1)
   ! ------
   IF (Iofset < 0) THEN
      ! ------ RETURN THE NULL DEFINED ATTRIBUTE IF ONE EXISTS
      ! ------ (I.E.   X=
      k = abs(Iofset) - 1
      is = Isatt - Iline
      DO i = 1, Nline
         is = is + Iline
         IF (Cscn(is + k + 1) == " " .AND. Cscn(is + k + 2) == " ") THEN
            Ipstat = 4
            Catt = Cscn(is)
            RETURN
         END IF
      END DO
      Ipstat = 0
      RETURN
   END IF
   ! ------
   is = Isatt - Iline
   DO i = 1, Nline
      is = is + Iline
      !     WRITE(3,*) 'ATT ',CSCN(IS)
      IF (Cscn(is) == Catt) THEN
         k = Iofset - 1
         IF (Cscn(is + k)/="=") GOTO 200
         ! ------ Check if null defined attribute character encountoured
         IF (Cscn(is + k + 1) == " " .AND. Cscn(is + k + 2) == " ") GOTO 300
         DO
            ctmp(1:1) = Cscn(is + k + 1)
            ctmp(2:2) = Cscn(is + k + 2)
            READ(ctmp, 99001, ERR=100) iatt
            !     WRITE(3,*)' IATT ',IATT,K,N,CTMP
            99001 FORMAT(i2)
            CALL vatt(iatt)
            k = k + 3
            IF (Cscn(is + k)/="+") GOTO 100
         END DO
      END IF
   END DO
   ! ------ UNDEFINED CHAR
   Ipstat = 3
   RETURN
   100 Ipstat = 0
   !     CALL WAITS(1.0)
   RETURN
   ! ------ ERROR ILLEGAL FORMAT
   200 Ipstat = 1
   RETURN
   ! ------ HERE FOR NULL DEFINED CHAR
   300 Ipstat = 2
END SUBROUTINE pscatt
