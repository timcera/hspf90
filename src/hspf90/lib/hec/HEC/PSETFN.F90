SUBROUTINE psetfn(Cinkey, Cstrng, Nstrng)
   USE hec_pchar_state, ONLY: c133, &
         cfunct, &
         ckey, &
         cspl
   USE hec_pint_state, ONLY: nkey, &
         ikey
   USE hec_pnums_state, ONLY: idsp
   USE hec_pfiles_state, ONLY: cfunfl, &
         ifun
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(1), INTENT(IN) :: Cinkey
   CHARACTER(*), INTENT(IN) :: Cstrng
   INTEGER, INTENT(IN) :: Nstrng
   !
   ! Local variable declarations
   !
   INTEGER :: i, icount, istat, istat1, istat2, istat3, istat4, istat5, j
   EXTERNAL waits, wind
   !
   ! End of declarations
   !

   !        SUBROUNTINE 'PSETFN' SETS A GIVEN KEY TO A GIVEN
   !        FUNCTION.  THE SUBROUNTINE HAS BEEN DESIGNED TO
   !        ACCESS THE FUNCTION FILE, MAKE THE NEEDED CHANGES,
   !        AND THEN CUT LOOSE FROM THE FILE.  THIS IS DONE TO
   !        SAVE TIME.  TO INSURE THAT TWO USERS DON'T TRY TO
   !        WRITE TO THE FILE AT THE SAME TIME, THEREBY KILLING
   !        THE PROGRAM WITH AN ERROR, THE SUBROUTINE HAS A BUILT-*
   !        IN WAITING MECHANISM.  IF A 'WRITE' STATEMENT TO THE
   !        FILE IS UNSUCCESSFUL, THE SUBROUTINE SIMPLY WAITS AND
   !        TRIES AGAIN.

   !ADD C.PCHAR
   !ADD C.PINT
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG

   !   ***
   !   ***
   !   ** REESTABLISH LINK WITH FILE IFUN
   !   ***
   icount = 0
   IF (IFun == -1) RETURN
   !     INQUIRE(FILE=CFUNFL,EXIST=LEXIST)
   !     IF (.NOT.LEXIST) THEN
   !        CALL CCREAT(CFUNFL,0,0,0,IERR)
   !        CALL CRETYP(CFUNFL,'00000164,0,IERR)
   !        WRITE (IDSP,99) CFUNFL
   !99      FORMAT (' FILE GENERATED: ',A)
   !     ENDIF
   OPEN(UNIT = IFun, FILE=CFunfl, ERR=100, IOSTAT=istat)
   100 IF (istat/=0) THEN
      !      IF (ISTAT .EQ. 77) THEN
      !       CALL WAITS (2.0)
      !       WRITE(IDSP,*) 'THE FILE IS IN USE => ',CFUNFL
      !       ICOUNT = ICOUNT + 1
      !       IF (ICOUNT .GT. 10) THEN
      !         WRITE(IDSP,120) CFUNFL
      !         GOTO 100
      !       END IF
      !      ELSE
      WRITE(IDsp, 99001) CFunfl
      99001 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
      CLOSE(UNIT = IFun)
      RETURN
      !      END IF
   END IF
   IF (NKey/=0) THEN
      DO i = 1, NKey
         IF (CKey(i) == Cinkey) GOTO 500
      END DO
   END IF

   IF (Nstrng < 0) GOTO 500
   NKey = NKey + 1
   CKey(NKey) = Cinkey
   IF (Nstrng == 0) THEN
      CFunct(NKey) = " "
   ELSE
      CFunct(NKey) = Cstrng(1:Nstrng)
   END IF
   IKey(NKey) = Nstrng
   IF (NKey == 1) GOTO 600
   CALL wind(IFun)
   icount = 0
   WRITE(IFun, 99004, ERR=200, IOSTAT=istat1) CKey(NKey), IKey(NKey)
   200 Loop_1_1: DO
      IF (istat1/=0) THEN
         IF (istat1 == 77) THEN
            CALL waits(2.0)
            WRITE(IDsp, *) "THE FILE IS IN USE => ", CFunfl
            icount = icount + 1
            IF (icount > 10) THEN
               WRITE(IDsp, 99002) CFunfl
               WRITE(IFun, 99004, ERR=200, IOSTAT=istat1) CKey(NKey), IKey(NKey)
               CYCLE
            END IF
         ELSE
            WRITE(IDsp, 99002) CFunfl
            CLOSE(UNIT = IFun)
            RETURN
         END IF
      END IF
      icount = 0
      EXIT Loop_1_1
   END DO Loop_1_1
   300 WRITE(IFun, 99005, ERR=400, IOSTAT=istat2) CFunct(NKey)
   400 IF (istat2/=0) THEN
      IF (istat2 == 77) THEN
         CALL waits(2.0)
         WRITE(IDsp, *) "THE FILE IS IN USE => ", CFunfl
         icount = icount + 1
         IF (icount > 10) THEN
            WRITE(IDsp, 99003) CFunfl
            GOTO 300
         END IF
      ELSE
         WRITE(IDsp, 99003) CFunfl
         CLOSE(UNIT = IFun)
         RETURN
      END IF
   END IF
   !   ***
   !   ***
   !   ** SEVERE TIES WITH IFUN
   !   ***
   CLOSE(UNIT = IFun)
   RETURN

   500 IF (Nstrng < 0) THEN
      !   ***
      !   ***
      !   ** REMOVE FUNCTION
      !   ***
      DO j = i, NKey - 1
         CKey(j) = CKey(j + 1)
         IKey(j) = IKey(j + 1)
         CFunct(j) = CFunct(j + 1)
      END DO
      NKey = NKey - 1
   ELSE
      IF (Nstrng == 0) THEN
         CFunct(i) = " "
      ELSE
         CFunct(i) = Cstrng(1:Nstrng)
      END IF
      IKey(i) = Nstrng
   END IF
   !   ***
   !   ***
   !   ** REWIND IFUN AND WRITE OUT ALL FUNCTIONS
   !   ***
   600 REWIND IFun
   C133(1:) = CSpl(4:4)
   icount = 0
   700 WRITE(IFun, 99005, ERR=800, IOSTAT=istat3) C133(1:1)
   800 IF (istat3/=0) THEN
      IF (istat3 == 77) THEN
         CALL waits(2.0)
         WRITE(IDsp, *) "THE FILE IS IN USE => ", CFunfl
         icount = icount + 1
         IF (icount > 10) THEN
            WRITE(IDsp, 99006) CFunfl
            GOTO 700
         END IF
      ELSE
         WRITE(IDsp, 99006) CFunfl
         CLOSE(UNIT = IFun)
         RETURN
      END IF
   END IF
   DO i = 1, NKey
      icount = 0
      850 WRITE(IFun, 99004, ERR=900, IOSTAT=istat4) CKey(i), IKey(i)
      900 IF (istat4/=0) THEN
         IF (istat4 == 77) THEN
            CALL waits(2.0)
            WRITE(IDsp, *) "THE FILE IS IN USE => ", CFunfl
            icount = icount + 1
            IF (icount > 10) THEN
               WRITE(IDsp, 99007) CFunfl
               GOTO 850
            END IF
         ELSE
            WRITE(IDsp, 99007) CFunfl
            CLOSE(UNIT = IFun)
            RETURN
         END IF
      END IF
      icount = 0
      950 WRITE(IFun, 99005, ERR=1000, IOSTAT=istat5) CFunct(i)
      1000 IF (istat5/=0) THEN
         IF (istat5 == 77) THEN
            CALL waits(2.0)
            WRITE(IDsp, *) "THE FILE IS IN USE => ", CFunfl
            icount = icount + 1
            IF (icount > 10) THEN
               WRITE(IDsp, 99008) CFunfl
               GOTO 950
            END IF
         ELSE
            WRITE(IDsp, 99008) CFunfl
            CLOSE(UNIT = IFun)
            RETURN
         END IF
      END IF
   END DO
   !   ***
   !   ***
   !   ** SEVERE TIES WITH IFUN
   !   ***
   CLOSE(UNIT = IFun)
   99002 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
   99003 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
   99004 FORMAT(a, 1X, i4)
   99005 FORMAT(a)
   99006 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
   99007 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
   99008 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
END SUBROUTINE psetfn
