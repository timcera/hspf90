SUBROUTINE pldfun(Istat)
   USE hec_pnums_state, ONLY: idsp
   USE hec_pfiles_state, ONLY: cfunfl, &
         ifun
   USE hec_pint_state, ONLY: nkey, &
         ikey
   USE hec_pchar_state, ONLY: ifunln, &
         maxfun, &
         cline, &
         cfunct, &
         ckey, &
         cspl
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: cequal
   INTEGER :: i, icount, iloop, istat2, j, l
   INTEGER, EXTERNAL :: intgr, iscan, nindx, nindxr
   LOGICAL :: lexist
   LOGICAL, SAVE :: lfirst
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PLDFUN' LOADS THE GIVEN FUNCTIONS INTO
   !        THE FUNCTION FILE.  THE SUBROUTINE HAS BEEN DESIGNED
   !        TO ACCESS THE FUNCTION FILE, READ THE FUNCTIONS,AND
   !        THEN CUT LOOSE FROM THE FILE.  THIS IS DONE TO SAVE
   !        TIME.  TO INSURE THAT TWO USERS DON'T TRY TO ACCESS
   !        THE FILE AT THE SAME TIME, THEREBY KILLING THE PRO-
   !        GRAM WITH AN ERROR, THE SUBROUTINE HAS A BUILT-IN
   !        WAITING MECHANISM.  IF AN 'OPEN' STATEMENT TO THE
   !        FILE IS UNSUCCESSFUL, THE SUBROUTINE SIMPLY WAITS
   !        AND TRIES AGAIN.

   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PINT
   !ADD C.PCHAR

   cequal = "="
   DATA lfirst/.TRUE./
   !   ***
   !   ***
   !   ** IF ON THE FIRST TRIP THROUGH THE SUBROUTINE, FIND OUT THE
   !   ** NAME OF THE FILE, AND SAVE THAT NAME IN A VARIABLE.
   !   ** ELSE, IF NOT THE FIRST TIME THROUGH THE SUBROUTINE, OPEN
   !   ** A LINE TO THE FILE WITH THE NAME THAT WAS STORED IN THE
   !   ** VARIABLE.
   !   ***
   IF (IFun == -1) RETURN
   INQUIRE(FILE=CFunfl, EXIST=lexist)
   IF (.NOT.lexist) RETURN
   IF (lfirst) THEN
      OPEN(UNIT = IFun, FILE=CFunfl, STATUS="OLD", ERR=50, IOSTAT=Istat)
      50 IF (Istat/=0) THEN
         !       IF (ISTAT .EQ. 77) THEN
         !        CALL WAITS (2.0)
         !        IF (ICOUNT.EQ.0)WRITE(IDSP,*)'THE FILE IS IN USE => ',CFUNFL
         !        ICOUNT = ICOUNT + 1
         !        IF (ICOUNT .GT. 10) THEN
         !          WRITE(IDSP,505) CFUNFL
         !          GOTO 504
         !        ENDIF
         !       ELSE
         WRITE(IDsp, 99001) CFunfl
         99001 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
         CLOSE(UNIT = IFun)
         RETURN
         !       END IF
      END IF
      lfirst = .FALSE.
   ELSE
      icount = 0
      OPEN(UNIT = IFun, FILE=CFunfl, STATUS="OLD", ERR=100, IOSTAT=istat2)
      100 IF (istat2/=0) THEN
         !        IF (ISTAT2 .EQ. 77) THEN
         !         CALL WAITS (2.0)
         !         IF (ICOUNT.EQ.0) WRITE (IDSP,*)'FILE IS IN USE => ',CFUNFL
         !         ICOUNT = ICOUNT+1
         !         IF (ICOUNT .GT. 10) THEN
         !           WRITE(IDSP,602) CFUNFL
         !           GOTO 600
         !         END IF
         !        ELSE
         WRITE(IDsp, 99002) CFunfl
         99002 FORMAT("**  WARNING:  NOT ABLE TO ACCESS FILE ", a)
         CLOSE(UNIT = IFun)
         RETURN
         !        END IF
      END IF
   END IF
   REWIND IFun
   READ(IFun, 99003, END=200) CLine
   i = nindx(CLine, CSpl(2:2))
   IF (i <= 0) THEN
      WRITE(IDsp, 99004)
      99004 FORMAT(" THE BLANK CHARACTER MAY NOT BE THE FUNCTION CHARACTER")
      STOP
   END IF
   CSpl(4:4) = CLine(i:i)
   iloop = 0
   Loop_1_1: DO
      READ(IFun, 99003, END=200) CLine
      i = nindx(CLine, CSpl(2:2))
      IF (i <= 0) THEN
         WRITE(IDsp, 99005)
         99005 FORMAT(" THE BLANK CHARACTER MAY NOT BE A DEFINED FUNCTION KEY")
         READ(IFun, 99003, END=200) CLine
         CYCLE
      END IF
      IF (CLine(i:i) == cequal) THEN
         WRITE(IDsp, 99006) cequal
         READ(IFun, 99003, END=200) CLine
         CYCLE
      END IF
      !   ***
      !   ***
      !   ** MUST USE 'ISCAN' BECAUSE CSPL IS MORE THAN ONE CHARACTER LONG
      !   ***
      j = iscan(CSpl, 1, 4, CLine, i, 1, l)
      IF (j == 0) THEN
         iloop = iloop + 1
         CKey(iloop) = CLine(i:i)
         l = nindx(CLine((i + 1):132), CSpl(2:2))
         IF (l <= 0) THEN
            IKey(iloop) = 0
            GOTO 120
         END IF
         l = l + i
         i = index(CLine(l:132), CSpl(2:2))
         IF (i <= 0) THEN
            IKey(iloop) = 0
            GOTO 120
         END IF
         IKey(iloop) = intgr(CLine, l, (i - 1), Istat)
         IF (Istat/=0) IKey(iloop) = 0
         120 READ(IFun, 99003, END=200) CLine
         CFunct(iloop)(1:IFUNLN) = CLine(1:IFUNLN)
         NKey = iloop
         IF (IKey(iloop) <= 0) IKey(iloop) = nindxr(CLine, CSpl(2:2))
         IF (IKey(iloop) > IFUNLN) THEN
            WRITE(IDsp, 99007) CKey(iloop), IFUNLN
            99007 FORMAT(" FUNCTION DEFINITION FOR ", a, " MUST NOT BE GREATER THAN", i3, &
                  " CHARACTERS")
            iloop = iloop - 1
         END IF
         IF (iloop >= MAXFUN) THEN
            READ(IFun, 99003, END=200) CLine
            WRITE(IDsp, 99008) MAXFUN
            99008 FORMAT(" NOT MORE THAN", i4, " FUNCTION KEYS MAY BE DEFINED")
            EXIT Loop_1_1
         END IF
      ELSE
         WRITE(IDsp, 99006) CSpl(j:j)
         READ(IFun, 99003, END=200) CLine
      END IF
   END DO Loop_1_1
   !   ***
   !   ***
   !   ** THIS LINE SEVERES THE TIE BETWEEN THE PROGRAM
   !   ** AND THE FILE IFUN.
   !   ***
   200 CLOSE(UNIT = IFun)
   99003 FORMAT(a)
   99006 FORMAT(" THE ", a, " CHARACTER MAY NOT BE A DEFINED FUNCTION KEY")
END SUBROUTINE pldfun
