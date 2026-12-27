SUBROUTINE pgtlin(Leof)
   USE hec_getline_state, ONLY: &
         LBoot
   USE hec_plot_state, ONLY: LPsetp
   USE hec_pnums_state, ONLY: ikb
   USE hec_pfiles_state, ONLY: cmacfl, &
         lmacop, &
         lkeyb, &
         imac, &
         ilog
   USE hec_plflag_state, ONLY: lmacro, &
         llog, &
         lscn, &
         lkblin, &
         lmov, &
         lpmt
   USE hec_pint_state, ONLY: inchr, &
         imacp, &
         jump, &
         npromt, &
         imxmcp
   USE hec_pchar_state, ONLY: imxmcp, &
         clbufm, &
         cline, &
         ckblin, &
         cspl, &
         cpromt
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   LOGICAL, INTENT(OUT) :: Leof
   !
   ! Local variable declarations
   !
   CHARACTER(40) :: cname
   INTEGER :: i, ifg, istat, np
   LOGICAL, SAVE :: lfirst
   LOGICAL :: lresp
   INTEGER, EXTERNAL :: nindx
   EXTERNAL anread, getnam, pldfun, pslscn, wind
   !
   ! End of declarations
   !

   !        SUBROUTINE 'PGTLIN' GETS A LINE OF DATA THAT WILL
   !        BECOME A LINE OF INPUT FOR THE USER'S NORMAL READ
   !        STATEMENT.  THE LINE OF DATA CAN BE OBTAINED FROM
   !        ONE OF THREE DIFFERENT SOURCES - A MACRO, MENU OR
   !        SIMPLY FROM THE KEYBOARD.  IF THE END OF THE FILE
   !        HAS BEEN REACHED, THE VARIABLE 'LEOF' IS SET TO
   !        TRUE AND IS SENT BACK TO THE CALLING PROGRAM.

   !ADD C.PNUMS
   !ADD C.PMENU
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PTAB
   !ADD C.PCCDEF

   DATA lfirst/.TRUE./

   !   ***
   !   ***
   !   ** ROUTINE TO GET NEW LINE FROM DESIRED DEVICE
   !   ***
   IF (.NOT.lfirst) GOTO 200
   IF (.NOT.LPsetp) CPromt = char(10) // "I>"
   lfirst = .FALSE.
   !   ***
   !   ***
   !   ** CHECK IF THIS IS RUNNING FROM A FILE (IJ OR JS)
   !   ***
   LKeyb = .FALSE.
   CALL getnam(IKb, cname, ifg)
   IF (cname(1:4) == "CON ") LKeyb = .TRUE.
   IF (cname(1:5) == "STDIN") LKeyb = .TRUE.
   !     IF (CNAME(1:5).EQ.'stdin') LKEYB = .TRUE.
   !     IF (IFG.NE.0) LKEYB = .TRUE.
   !   ***
   !   ***
   !   ** LOAD FUNCTIONS FIRST
   !   ***
   IF (LLog) CALL wind(ILog)
   IF (.NOT.LMacop) THEN
      IF (IMac == -1) GOTO 100
      IF (CMacfl(1:2) == "  ") GOTO 100
      OPEN(UNIT = IMac, FILE=CMacfl, STATUS="OLD", IOSTAT=istat, ERR=100)
      LMacop = .TRUE.
   END IF
   REWIND IMac
   READ(IMac, 99001, END=100) CLine
   IF (CLine(1:3) == "CC ") THEN
      i = nindx(CLine(4:132), " ") + 3
      IF ((i - 3) > 0) CSpl(1:1) = CLine(i:i)
      READ(IMac, 99001, END=100) CLine
   END IF
   IF (CLine(1:10) == "BOOTSTRAP ") LBoot = .TRUE.
   100 CALL pldfun(istat)
   !     CREG='XXX'
   !     CALL GSTRRG ('SFN',CREG,NREG,ISTAT)
   !     IF(CREG(1:3).EQ.'OFF') THEN
   !     LFUN = .FALSE.
   !     ELSE
   !     LFUN = .TRUE.
   !     ENDIF
   IF (LBoot) THEN
      READ(IMac, 99001, END=200) CLine
      RETURN
   END IF
   200 INchr = 132

   !     GIVE PRIORITY TO SCREENS OVER MACROS, SO THAT A MACRO
   !     WILL HOLD FOR A SCREEN RESPONSE

   IF (LScn) THEN
      CALL pslscn(lresp)
      IF (lresp) THEN
         !   ***
         !   ***
         !   ** GOT LINE, RETURN
         !   ***
         Leof = .FALSE.
         RETURN
      END IF
   END IF

   !     GIVE PRIORITY TO "KBLINE" A ONE LINE RESPONSE FROM THE KEYBOARD
   !     WHILE A MACRO IS RUNNING - THE MACRO CONTINUES AFTER THE RESPONSE
   IF (LKblin) THEN
      LKblin = .FALSE.
      GOTO 300
   END IF

   IF (IMacp == IMXMCP) THEN
      LMacro = .FALSE.
      IF (JUmp == 0) GOTO 300
      !       CALL CNTRLX(-4)
      !       CALL CNTRLX(JUMP)
      JUmp = 0
   END IF
   !   ***
   !   ***
   !   ** GET MACRO LINE FROM BUFFER
   !   ***
   IF (LMacro) THEN
      CLine = CLbufm(IMacp + 1)
      IMacp = IMacp + 1
      Leof = .FALSE.
      RETURN
   END IF
   !   ***
   !   ***
   !   ** GET MENU RESPONSE
   !   ***
   !     IF (LMENU) THEN
   !     INCHR = 132
   !     CALL PANRED(IKB,CPROMT,NPROMT,CLINE,INCHR)
   !       IF (DIE) RETURN
   !       GO TO 1000
   !     ENDIF
   !   ***
   !   ***
   !   ** MUST BE FROM KEYBOARD

   !   ***
   300 IF (.NOT.LKeyb) THEN
      READ(IKb, 99001, END=400) CLine
   ELSE
      INchr = 132
      ! ------ SET PROMPT VISIBILITY AND POSITION
      IF (LMov) THEN
         np = NPromt
         IF (.NOT.LPmt) np = 0
      ELSE
         np = -NPromt
         IF (.NOT.LPmt) np = -99
      END IF
      LPmt = .TRUE.
      LMov = .TRUE.
      CALL anread(IKb, CPromt, np, CLine, INchr)
      IF (INchr < 0) THEN
         IF (INchr == -1) GOTO 400
         IF (INchr == -2) INchr = len(CLine)
         IF (INchr == -3) THEN
            CLine = CSpl(1:1) // "RUN #INACT"
            INchr = 11
         ELSE IF (INchr == -4) THEN
            CLine = CSpl(1:1) // "RUN #TIMEOUT"
            INchr = 13
         END IF
      END IF
      IF (INchr < len(CLine)) CLine(INchr + 1:) = " "
   END IF
   CKblin = CLine
   Leof = .FALSE.
   RETURN
   !   ***
   !   ***
   !   ** SET EOF CONDITION  ($EOF)
   !   ***
   400 Leof = .TRUE.
   RETURN
   99001 FORMAT(a)
END SUBROUTINE pgtlin
