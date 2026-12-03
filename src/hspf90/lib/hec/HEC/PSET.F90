SUBROUTINE pset(Cinstr, Cpram, Npram)
   USE hec_plot_state, ONLY: LPsetp
   USE hec_pchar_state, ONLY: cspl, &
         cpromt
   USE hec_pint_state, ONLY: npromt
   USE hec_plflag_state, ONLY: lecho, &
         llog, &
         lbecho
   USE hec_pnums_state, ONLY: ikb, &
         idsp
   USE hec_pfiles_state, ONLY: clogfl, &
         lkeyb, &
         ilog
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Cinstr
   CHARACTER(*), INTENT(IN) :: Cpram
   INTEGER, INTENT(IN) :: Npram
   !
   ! Local variable declarations
   !
   CHARACTER(40) :: cname
   INTEGER :: ifg
   EXTERNAL getnam, wind
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PSET' SETS THE VARIOUS FLAGS THAT PREAD
   !        USES.  THE NAME OF THE FLAG IS SENT, ALONG WITH
   !        THE VALUE THE FLAG IS TO BE SET TO, AND THE NUMBER
   !        OF CHARACTERS IN THE INSTRUCTION.  THE PROMT CAN
   !        BE CHANGED BY SENDING "PROM" IN 'CINSTR', AND THE
   !        NEW PROMT IN 'CPRAM'.

   !ADD C.PCHAR
   !ADD C.PINT
   !ADD C.PLFLAG
   !ADD C.PNUMS
   !ADD C.PFILES

   IF (len(Cinstr) >= 4) THEN
      IF (Cinstr(1:4) == "LOGF") THEN

         LLog = .FALSE.
         IF (ILog == -1) RETURN
         IF (Cpram(1:2) == "ON") THEN
            LLog = .TRUE.
            !        INQUIRE(FILE=CLOGFL,EXIST=LEXIST)
            !        IF (.NOT.LEXIST) THEN
            !           CALL CCREAT(CLOGFL,0,0,0,IERR)
            !           CALL CRETYP(CLOGFL,'00000164,0,IERR)
            !           WRITE (IDSP,11) CLOGFL
            !11         FORMAT (' FILE GENERATED: ',A)
            !        ENDIF
            OPEN(UNIT = ILog, FILE=CLogfl)
            CALL wind(ILog)
         END IF
         RETURN
      ELSE IF (Cinstr(1:4) == "LOGN") THEN

         ILog = Npram
         RETURN
      ELSE IF (Cinstr(1:4) == "ECHO") THEN

         LEcho = .FALSE.
         IF (Cpram(1:2) == "ON") LEcho = .TRUE.
         RETURN
      ELSE IF (Cinstr(1:4) == "PROM") THEN
         !   ***
         !   ***
         !   ** IF THE USER SETS 'CINSTR' TO "PROM" THE PROMPT CAN BE
         !   ** CHANGED.  THE NEW PROMPT IS STORED IN 'CPRAM' AND
         !   ** CAN BE UP TO 60 CHARACTERS LONG.
         !   ***
         IF (Npram > 0) THEN
            LPsetp = .TRUE.
            IF (Npram > 60) GOTO 100
            NPromt = Npram
            CPromt = Cpram
         ELSE
            LPsetp = .FALSE.
            NPromt = 0
         END IF
         RETURN
      ELSE IF (Cinstr(1:4) == "BECH") THEN

         LBecho = .FALSE.
         IF (Cpram(1:2) == "ON") LBecho = .TRUE.
         LEcho = .FALSE.
         IF (LBecho) LEcho = .TRUE.
         RETURN
      ELSE
         IF (Cinstr(1:4) == "INPU") GOTO 200
         IF (Cinstr(1:4) == "UNIT") GOTO 200
         IF (Cinstr(1:4) == "CCOM") THEN

            CSpl(1:1) = Cpram(1:1)
            RETURN
         END IF
      END IF
   END IF

   100 WRITE(IDsp, 99001) Cinstr, Cpram, Npram
   99001 FORMAT(" PSET - Illegal parameter ", a, 2X, a, 2X, i8)
   RETURN

   200 IKb = Npram
   LKeyb = .FALSE.
   CALL getnam(IKb, cname, ifg)
   IF (cname(1:4) == "CON ") LKeyb = .TRUE.
   IF (cname(1:5) == "STDIN") LKeyb = .TRUE.
   !     IF (CNAME(1:5).EQ.'stdin') LKEYB = .TRUE.
   !     IF (IFG.NE.0) LKEYB = .TRUE.
   RETURN

END SUBROUTINE pset
