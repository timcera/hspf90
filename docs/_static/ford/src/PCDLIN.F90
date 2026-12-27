!         Specify Interface to System Routine

!     INTERFACE TO INTEGER*2 FUNCTION SYSTEM [C]
!    +(STR1[REFERENCE])
!     CHARACTER*1 STR1
!     END

SUBROUTINE pcdlin
   USE hec_die_state, ONLY: DIe
   USE hec_table_state, ONLY: LTabex
   USE hec_pint_state, ONLY: ilinep, &
         nf, &
         ibf, &
         ilf, &
         idt, &
         ipt, &
         imacp, &
         nkey, &
         imatch, &
         jump, &
         ikey, &
         itbl, &
         imxmcp
   USE hec_pchar_state, ONLY: imxmcp, &
         ifunln, &
         c133, &
         clbufm, &
         cline, &
         ckblin, &
         clinsv, &
         cfunct, &
         ckey, &
         cspl
   USE hec_pnums_state, ONLY: idsp, &
         idig
   USE hec_pfiles_state, ONLY: cmacfl, &
         clogfl, &
         cscnfl, &
         chlpfl, &
         lmacop, &
         isct, &
         imac, &
         imen, &
         ilog, &
         iscn
   USE hec_plflag_state, ONLY: &
         lmacro, &
         lmenu, &
         lminus, &
         lecho, &
         lfun, &
         llearn, &
         lcmd, &
         llog, &
         lscn, &
         lkblin, &
         lmov, &
         lpmt, &
         lauto, &
         lvscn, &
         liscn, &
         lpauz, &
         lteach
   USE hec_pnames_state, ONLY: cnamen, &
         cnamac
   USE hec_pmenu_state, ONLY: ldpmen, &
         lrgmen
   USE hec_pline_state, ONLY: clist, &
         carrow, &
         nlist, &
         kkey
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: cdquot, ch1, csquot, ctkey
   CHARACTER(8) :: cmd, copt, ctmp
   CHARACTER(80) :: cmess
   CHARACTER(6) :: cmode
   CHARACTER(3) :: coff
   CHARACTER(3), DIMENSION(7) :: cresp
   CHARACTER(4) :: csymb
   INTEGER :: i, ibias, icol, idummy, iend, iflevl, il, ilngth, ilstch, ipos, irow, istart, &
         istmac, istmen, istx, itim, iwaste, iz, j, jmxnch, n, nc, nchrs, nmatch, nmess
   INTEGER, DIMENSION(20) :: ief
   INTEGER, EXTERNAL :: intgr, iscan, nindx
   LOGICAL, EXTERNAL :: lcopts
   LOGICAL :: leq, lexist, lopen, lreg, ltmp
   LOGICAL, SAVE :: lfirst, lifdon
   EXTERNAL chrlnb, chrwt, findlm, gtcopt, pdisp, pedit, pldmac, pldscn, psetfn, upcase, verase, &
         verasg, vmovcr, waits, wind
   !
   ! End of declarations
   !

   !           SUBROUTINE 'PCDLIN' CHECKS A LINE OF DATA FOR A
   !           PREAD COMMAND.
   !           THE SUBROUTINE DETERMINES WHICH COMMAND HAS BEEN
   !           GIVEN THEN EXECUTES THE COMMAND.  FOR CLARITY THE
   !           SUBROUTINE HAS BEEN DIVIDED INTO THE SECTIONS THAT
   !           EXECUTE THE VARIOUS COMMANDS.

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PTAB
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PNAMES
   !ADD C.PMENU
   !ADD C.PERROR
   !ADD C.PLINE

   !   ***
   !     CHARACTER*18 CCONT2
   !     INTEGER*2 SYSTEM
   !     INTEGER system

   DATA lfirst/.TRUE./
   DATA lifdon/.TRUE./

   LCmd = .FALSE.

   csquot = char(39)
   cdquot = char(34)
   coff(1:3) = char(27) // char(33) // char(56)
   !   ***
   !   ** IF THIS IS THE FIRST TIME IN THE SUBROUTINE
   !   ** DETERMINE THE TYPE OF TERMINAL BEING USED
   !   ** AND THE REGISTER.
   !   ***
   !---- IF (LFIRST) THEN
   !      CALL GSTRRG('STM',CCONT2,ICONT2,ISTAT2)
   !      IF ( CCONT2(1:2) .EQ. '42' ) CCONT2(1:2) = '41'
   lfirst = .FALSE.
   !---- END IF
   !   ***
   ! ------ If LPAUZ is true we want to disgard the current line
   ! ------ By treating it like a pread comment and continuing
   IF (LPauz) THEN
      LPauz = .FALSE.
      CLine = CSpl(1:1) // "* "
   END IF
   Loop_1_1: DO
      ! ------
      ! ------ CHECK FOR LTEACH LINE, THIS IS DONE WHEN !KBLINE IS USED TO
      ! ------ READ A LINE FROM THE KEYBOARD THAT SHOULD NOT BE PASSED TO
      ! ------ THE PROGRAM.  TEACH THE SYMBOL ON THE KBLINE COMMAND THE STRING

      ! ------
      IF (LTeach) THEN
         LTeach = .FALSE.
         cmess = CLine
         CLine = CSpl(1:1) // "TEACH " // csymb // " " // cmess
         CLinsv = CLine
      END IF
      ! ------
      !   ***
      !   ** SCAN FOR (!)
      !   ***
      ! ------

      ! ------
      IF (CLine(1:1)/=CSpl(1:1)) GOTO 800

      LCmd = .TRUE.
      !   ***
      !   ***
      !   ** LOOK FOR FIRST NON-BLANK STARTING IN COL 2
      !   ***
      ILinep = (nindx(CLine(2:), " ") + 1)
      !   ***
      !   ***
      !   ** BRANCH IF LINE BLANK
      !   ***
      IF ((ILinep - 1) <= 0) GOTO 900
      !   ***
      !   ***
      !   ** CHECK FOR '/' OR '*' AS FIRST NONBLANK CHARACTER AFTER FIRST
      !   ** POSITION.  IF THIS IS THE CASE, BRANCH OR RETURN RESPECTIVELY.
      !   **            '/' ===>  DENOTES OPCOM COMMAND
      !   **            '*' ===>  DENOTES A COMMENT LINE (=IGNORE)
      !   ***
      IF (CLine(ILinep:ILinep) == "/") GOTO 800
      IF (CLine(ILinep:ILinep) == "*") GOTO 800
      !   ***
      !   ***
      !   ** CHECK FOR '=' PRECEEDING COMMAND
      !   ***
      leq = .FALSE.
      IF (CLine(ILinep:ILinep) == "=") THEN
         leq = .TRUE.
         ILinep = ILinep + 1
      END IF
      jmxnch = len(CLine)
      il = (jmxnch - ILinep + 1)
      NF = -20
      CALL findlm(CLine, ILinep, il, NF, IBf, ILf, IDt, IPt, ITbl)
      IF (NF <= 0) GOTO 800
      IF (ILf(1) <= 0) GOTO 800
      !   ***
      !   ***
      !   ** LOOK FOR  '-'
      !   ***
      LMinus = .FALSE.
      IF (CLine(IBf(1):IBf(1)) == "-") THEN
         LMinus = .TRUE.
         IBf(1) = IBf(1) + 1
         ILf(1) = ILf(1) - 1
      END IF
      !   ***
      DO i = 1, NF
         ief(i) = IBf(i) + ILf(i) - 1
      END DO
      !   ***

      ! ------ Check for options on command, GTCOPT will blank option area

      CALL gtcopt(CLine(IBf(1):ief(1)), copt, nchrs)
      ief(1) = ief(1) - nchrs
      ILf(1) = ILf(1) - nchrs

      !   ** CHECK IF VALID COMMAND
      !   ***
      cmd = CLine(IBf(1):ief(1))
      nc = ILf(1)
      CALL upcase(cmd(1:nc))
      nmatch = 0
      DO i = 1, NList
         IF (cmd(1:nc) == CList(i)(1:nc)) THEN
            IMatch = i
            nmatch = nmatch + 1
         END IF
      END DO
      IF (nmatch > 1 .AND. cmd(1:nc)/="ELSE") THEN
         WRITE(IDsp, *) "ABBREVIATED COMMAND DOES NOT IDENTIFY" // " A UNIQUE COMMAND"
      ELSE
         nmatch = 1
      END IF
      !   ***
      !   ***
      !   ** BRANCH ON ERROR
      !   ***
      IF (nmatch/=1) GOTO 900
      !   ***
      !   ***
      !   ** PROCESS COMMAND
      !   ** NOTE:  THE '/' COMMAND BYPASSES THIS CODE AND GOES TO 4000
      !   **        THE '*' COMMAND BYPASSES THIS CODE AND RETURNS
      !   ***
      IF (IMatch == 1) THEN
      ELSE IF (IMatch == 2) THEN

         !      ************************************************************
         !      *   L E A R N                                              *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE LEARN       *
         !      *   COMMAND.  THROUGH LEARN THE USER CAN "REMEMBER" THE    *
         !      *   LINES ENTERED WHILE LEARNING.  THESE LINES ARE STORED  *
         !      *   IN A MACRO AT THE END OF THE MACRO FILE.               *
         !      ************************************************************

         IF (IMac == -1) GOTO 800
         IF (LMinus) THEN
            IF (.NOT.LLearn) GOTO 900
            LLearn = .FALSE.
            CALL wind(IMac)
            WRITE(IMac, 99002)
            99002 FORMAT("ENDMACRO")
            GOTO 800
         ELSE IF (LLearn) THEN
            WRITE(IDsp, *) " CANNOT PERFORM A LEARN COMMAND WHILE A LEARN" // " IS IN PROGRESS"
            GOTO 800
         ELSE IF (NF <= 1) THEN
            WRITE(IDsp, *) " MUST SUPPLY MACRO NAME"
            GOTO 800
         ELSE IF ((NF > 2) .OR. (ILf(2) > 8)) THEN
            WRITE(IDsp, *) " MACRO NAME MUST BE 1-8 ALPHANUMERIC CHARACTERS"
            GOTO 800
         ELSE IF (IDt(2) == 3) THEN
            WRITE(IDsp, *) " MACRO NAME MUST NOT BE ENCLOSED IN QUOTES"
            GOTO 800
         ELSE
            IF (.NOT.LMacop) THEN
               !           INQUIRE(FILE=CMACFL,EXIST=LEXIST)
               !           IF (.NOT.LEXIST) THEN
               !              CALL CCREAT(CMACFL,0,0,0,IERR)
               !              CALL CRETYP(CMACFL,'00000164,0,IERR)
               !              WRITE (IDSP,264) CMACFL
               !264           FORMAT (' FILE GENERATED: ',A)
               !           ENDIF
               OPEN(UNIT = IMac, FILE=CMacfl)
               LMacop = .TRUE.
            END IF
            LLearn = .TRUE.
         END IF
         CNamac = "        "
         CNamac = CLine(IBf(2):(IBf(2) + ILf(2) - 1))
         CALL upcase(CNamac)
         j = 0
         !   ***
         !   ***
         !   ** SEARCH FOR MACRO
         !   ***
         REWIND ISct
         REWIND IMac
         EXIT Loop_1_1
      ELSE IF (IMatch == 3) THEN

         !      ************************************************************
         !      *   E C H O                                                *
         !      *                                                          *
         !      *   THIS SECTION OF THE PROGRAM SIMPLY TURNS THE ECHO ON   *
         !      *   OR OFF DEPENDING ON WHAT THE USER SPECIFIES.           *
         !      ************************************************************

         LEcho = .TRUE.
         IF (LMinus) LEcho = .FALSE.
         GOTO 800
      ELSE IF (IMatch == 5) THEN

         !      ************************************************************
         !      *   K E Y B O A R D                                        *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE KEYBOARD    *
         !      *   COMMAND.  THE TABLET IS TURNED OFF IF THE USER WANTS   *
         !      *   CONTROL VIA THE KEYBOARD.                              *
         !      ************************************************************

         LMacro = .FALSE.
         !   ***
         !   ***
         !   ** TURN OFF TABLET
         !   ***
         IF (LMenu) THEN
            CALL chrwt(IDig, coff, 3)
            LMenu = .FALSE.
         END IF

         !      ************************************************************
         !      *   H A R D C O P Y                                        *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE HARDCOPY    *
         !      *   COMMAND.  FIRST, THE TYPE OF THE TERMINAL BEING USED   *
         !      *   IS DETERMINED, THEN THE WILL PRODUCE HARDCOPY DEPEND-  *
         !      *   ING ON WHAT TYPE OF TERMINAL IS BEING USED.            *
         !      ************************************************************

         !   ***
         !   ***
         !   ** CHECK REGS FOR TERM TYPE
         !   ***
         !     IF(ISTAT2.NE.0) GO TO 630
         !   ***
         !   ***
         !   ** CHECK FOR TEK 4014
         !   ***
         !     IF ((CCONT2(1:4) .EQ. '4014') .OR. (CCONT2(1:4) .EQ. 'TABG')) THEN
         !      CPRINT(1:2) = CHAR(27)//CHAR(23)
         !      CALL CHRWT (IDSP,CPRINT,2)
         !      CALL WAITS(10.0)
         !      ELSE IF (CCONT2(1:2) .EQ. '41') THEN
         !       CALL CHRWT(IDSP,CHAR(27)//'KH1',4)
         !     END IF
         GOTO 800
      ELSE IF (IMatch == 6) THEN
         GOTO 800
      ELSE IF (IMatch == 7) THEN

         !      ************************************************************
         !      *   F U N C T I O N                                        *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE FUNCTION    *
         !      *   COMMAND.  FIRST, THE FUNCTION KEY IS DETERMINED, AS    *
         !      *   WELL AS ITS DEFINITION, THEN THE USER IS SHOWN THE     *
         !      *   NEWLY DEFINED FUNCTION.                                *
         !      ************************************************************

         IF (LMinus) LFun = .FALSE.
         IF (.NOT.(LMinus)) THEN
            IF (.NOT.leq) THEN
               LFun = .TRUE.
            ELSE IF (NKey > 0) THEN
               WRITE(IDsp, *) "THE FUNCTION CHARACTER IS ", CSpl(4:4)
               DO i = 1, NKey
                  IF (IKey(i) > 0) THEN
                     C133 = (CFunct(i)(1:IKey(i)))
                  ELSE
                     C133 = " "
                  END IF
                  C133((IKey(i) + 1):) = CArrow
                  CALL chrlnb(C133, nc)
                  IF (ichar(CKey(i)) < 32) THEN
                     ctkey = char((ichar(CKey(i))) + 64)
                     WRITE(IDsp, 99003) ctkey, C133(1:nc + 1)
                     99003 FORMAT(" FUNCTION: CONTROL-", a, "  ===>", a)
                  ELSE
                     WRITE(IDsp, 99004) CKey(i), C133(1:nc + 1)
                     99004 FORMAT(" FUNCTION: ", a, "  ===>", a)
                  END IF
               END DO
            END IF
         END IF
         GOTO 800
      ELSE IF (IMatch == 8) THEN

         !      ************************************************************
         !      *   J C L                                                  *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE JCL COMMAND.*
         !      *   IF THE USER SPECIFIES THE JCL COMMAND, A MESSAGE IS    *
         !      *   CREATED THAT SPECIFIES THAT THE USER HAS MADE A REQUEST*
         !      *   TO PERFORM A JCL FUNCTION.                             *
         !      ************************************************************

         IF (NF/=1) THEN
            !     CMESS = '*JOBCNTRL'
            !     CMESS = 'COMMAND'//CHAR(0)
            !     NMESS=9
            !     WRITE (*,*) ' Enter EXIT to return from Operating System'
            nmess = IBf(NF) + ILf(NF) - IBf(2)
            cmess = CLine(IBf(2):IBf(2) + nmess - 1)
            !     CMESS = CMESS(1:NMESS)//CHAR(0)
            !     REWIND ISCT
            !     CALL XQTJCL(ISCT,CMESS,NMESS)
            !     GO TO 8000
         END IF
         GOTO 800
      ELSE IF (IMatch == 9) THEN

         !      ************************************************************
         !      *   C O E D                                                *
         !      *                                                          *
         !      *   THIS SECTION OF THE PROGRAM HANDLES THE COED COMMAND.  *
         !      *   SIMILAR TO JCL, A MESSAGE IS CREATED THAT SPECIFIES    *
         !      *   THAT THE USER HAS MADE A REQUEST TO PERFORM A COED     *
         !      *   FUNCTION.                                              *
         !      ************************************************************

         !     CMESS = '*COED'
         !     CMESS = 'COED'
         IF (NF <= 1) GOTO 900
         IF (ILf(2) <= 0) GOTO 900
         nmess = ILf(NF) + IBf(NF) - IBf(2)
         cmess(7:) = CLine(IBf(2):IBf(2) + nmess)
         !     CMESS = CMESS(1:6+NMESS)//CHAR(0)
         nmess = nmess + 6
         GOTO 800
      ELSE IF (IMatch == 10) THEN

         !      ************************************************************
         !      *    L O G                                                 *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE LOG        *
         !      *    COMMAND.  THE LOG IS SIMPLY TURNED ON OR OFF.         *
         !      ************************************************************

         IF (ILog/=-1) THEN
            INQUIRE(FILE=CLogfl, OPENED=LLog, EXIST=lexist)
            !        IF (.NOT.LEXIST) THEN
            !           CALL CCREAT(CLOGFL,0,0,0,IERR)
            !           CALL CRETYP(CLOGFL,'00000164,0,IERR)
            !           WRITE (IDSP,1001) CLOGFL
            !1001       FORMAT (' FILE GENERATED: ',A)
            !        ENDIF
            IF (.NOT.LLog) OPEN(UNIT = ILog, FILE=CLogfl)
            LLog = .NOT.LMinus
         END IF
         GOTO 800
      ELSE IF (IMatch == 11) THEN

         !      ************************************************************
         !      *    T E A C H                                             *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE TEACH      *
         !      *    COMMAND.  TEACH ALLOWS THE USER TO EITHER ADD OR      *
         !      *    DELETE A FUNCTION FROM THE FUNCTION FILE.             *
         !      ************************************************************

         il = (jmxnch - ILinep + 1)
         NF = -20
         lreg = .FALSE.
         CALL findlm(CLinsv, ILinep, il, NF, IBf, ILf, IDt, IPt, ITbl)
         IF (LMinus .AND. (NF > 2)) GOTO 900
         IF (NF < 2) GOTO 900
         !X    IF (.NOT.LMINUS .AND. NF.EQ.2) THEN
         !     MUST BE A TEACH THAT IS TO USE THE LAST KBLINE ENTRY
         !X    IB = IBF(2) + ILF(2) + 1
         !X    CALL CHRLNB ( CKBLIN, NB )
         !X    IF (NB.LT.1) GO TO 9000
         !X    CLINSV(IB:IB+NB-1) = CKBLIN(1:NB)
         !X    GO TO 1100
         !X    ENDIF
         !     NOW CHECK IF THE 3RD FIELD IS A REG REFERENCE
         !     IF (NF.EQ.3.AND.ILF(3).EQ.4.AND.IDT(3).LT.3) THEN
         !     IF (CLINSV(IBF(3):IBF(3)).EQ.'#') THEN
         !     CALL GSTRRG (CLINSV(IBF(3)+1:IBF(3)+3),
         !    1  CLINSV(IBF(3):IBF(3)+IFUNLN-1),NC,IST)
         !     IF (IST.NE.0) THEN
         ! ------ DEFINE AS ZERO LENGTH FUNCTION
         !     NC = 0
         !     ENDIF
         !     CLINSV(IBF(3)+NC:) = ' '
         !     GO TO 1100
         !     ENDIF
         !     ENDIF

         !     NOW CHECK IF THIRD FIELD IS A FORCED FUNCTION REF - ONE ONLY

         !     IF(NF.EQ.3.AND.ILF(3).EQ.2.AND.IDT(3).LT.3) THEN
         !     IF(CLINSV(IBF(3):IBF(3)).EQ.CSPL(4:4)) THEN
         !     DO 1161 K=1,NKEY
         !     IF(CKEY(K).EQ.CLINSV(IBF(3)+1:IBF(3)+1)) THEN
         !     CLINSV(IBF(3):IBF(3)+IFUNLN-1)= CFUNCT(K)
         !     GO TO 1100
         !     ENDIF
         !1161 CONTINUE
         !     ENDIF
         !     ENDIF

         !     IF (ILF(2).EQ.4) THEN
         !     IF (IDT(2).EQ.3) GO TO 9000
         !     CHECK FOR REGISTER REFERENCE
         !     IF (CLINSV(IBF(2):IBF(2)).NE.'#') GO TO 9000
         !     LREG = .TRUE.
         !     GO TO 1110

         !     ELSE IF (ILF(2).NE.1) THEN
         !     GO TO 9000
         !     ENDIF

         ch1 = CLinsv(IBf(2):IBf(2))
         ipos = iscan(CSpl, 1, 4, ch1, 1, 1, idummy)
         IF (ipos > 0) THEN
            WRITE(IDsp, 99005) CSpl(ipos:ipos)
            99005 FORMAT(" THE ", a, " CHARACTER MAY NOT BE A DEFINED FUNCTION KEY")
            GOTO 900
         END IF
         DO j = 1, NKey
            i = j
            IF (CKey(i) == ch1) GOTO 400
         END DO
         IF (LMinus) GOTO 900
         i = NKey + 1
         IF (i <= KKey) GOTO 400
         GOTO 900
      ELSE IF (IMatch == 12) THEN
         !   ***

         !      ************************************************************
         !      *    ?                                                     *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE '?'        *
         !      *    COMMAND.  A LIST OF VALID PRE-READ COMMANDS ARE       *
         !      *    DISPLAYED FOR THE USER.                               *
         !      ************************************************************

         IF (NF < 2) THEN
            WRITE(IDsp, 99006)
            99006 FORMAT(" VALID PRE-READ COMMANDS")
            WRITE(IDsp, 99007)(CList(i), i = 1, NList)
            99007 FORMAT(8(1X, a))

            !     --- Use functions unit since it is not currently in use.

            !        IHLP = IFUN
            !        IF (IHLP.NE.-1) THEN
            !        OPEN (UNIT=IHLP,FILE=CHLPFL,STATUS='OLD',ERR=1220)
            !        CALL MESSAG (IHLP, IDSP, CLINE(IBF(2):IBF(2)+ILF(2)-1))
            !        CLOSE (UNIT=IHLP)
            !        ENDIF
         END IF
         GOTO 800

         WRITE(IDsp, *) "HELP FILE, ", CHlpfl, ", NOT AVAILABLE"
         GOTO 800
      ELSE IF (IMatch == 13) THEN

         !      ************************************************************
         !      *    C H A I N                                             *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE CHAIN      *
         !      *    COMMAND.  THE MESSAGE THAT SIGNIFIES THE CHAIN        *
         !      *    COMMAND IS STORED IN A CHARACTER VARIABLE, THEN       *
         !      *    CONTROL OF THE SUBROUTINE IS SENT TO THE AREA THAT    *
         !      *    WILL RELINQUISH PRE-READ'S CONTROL TO WHAT (OR        *
         !      *    WHERE) THE CHAIN COMMAND SPECIFIES.                   *
         !      ************************************************************

         IF (NF < 2) GOTO 900
         CALL chrlnb(CLine, nmess)
         nmess = nmess - IBf(2) + 1
         cmess = CLine(IBf(2):(IBf(2) + nmess - 1))
         cmess = cmess // char(0)
         GOTO 800
      ELSE IF (IMatch == 14) THEN

         !      ************************************************************
         !      *    S T A T U S                                           *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE STATUS     *
         !      *    COMMAND.  STATUS SIMPLY SHOWS THE USER THE STATUS OF  *
         !      *    THE SIX PRE-READ INPUT AND FUNCTIONAL FILES (MACRO,   *
         !      *    MENU,ECHO,FUNCTION,LEARN,& LOG).                      *
         !      ************************************************************

         !      16 AUG 88 Alaric Clinton - rewritten to show the macro
         !        buffer size and the number of lines avialable

         DO i = 1, 7
            cresp(i) = "OFF"
         END DO

         IF (LMacro) cresp(1) = "ON"
         IF (LMenu) cresp(2) = "ON"
         IF (LEcho) cresp(3) = "ON"
         IF (LFun) cresp(4) = "ON"
         IF (LLearn) cresp(5) = "ON"
         IF (LLog) cresp(6) = "ON"
         IF (LAuto) cresp(7) = "ON"

         WRITE(IDsp, "(1X,A,/)") "FLAG STATUS"

         !       WRITE (IDSP,'(1X,A11,A3,2(5X,A,1X,I3))') 'MACRO      ',CRESP(1),
         WRITE(IDsp, "(1X,A11,A3,2(5X,A,1X,I2))") "MACRO      ", cresp(1), &
               "buffer lines filled", IMXMCP - IMacp, "available", IMacp
         WRITE(IDsp, "(1X,A11,A3)") "MENU       ", cresp(2)
         WRITE(IDsp, "(1X,A11,A3)") "ECHO       ", cresp(3)
         WRITE(IDsp, "(1X,A11,A3)") "FUNCTION   ", cresp(4)
         WRITE(IDsp, "(1X,A11,A3)") "LEARN      ", cresp(5)
         WRITE(IDsp, "(1X,A11,A3)") "LOG        ", cresp(6)
         WRITE(IDsp, "(1X,A11,A3/)") "AUTOSCREEN ", cresp(7)

         WRITE(IDsp, *) "THE COMMAND CHARACTER IS  ", CSpl(1:1)
         WRITE(IDsp, *) "THE FUNCTION CHARACTER IS ", CSpl(4:4)
         GOTO 800
      ELSE IF (IMatch == 15) THEN

         !      ************************************************************
         !      *    P A G E                                               *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE PAGE       *
         !      *    COMMAND.  IF THE USER SPECIFIES THIS COMMAND, THE     *
         !      *    PAGE WILL BE ADVANCED.  If arg 1 is GRAPHIC then      *
         !      *    a graphics clear will be output  else if = PRINTER a  *
         !      *    FF (form feed will be output.  If = TEKSEG all        *
         !      *    segments will be made invisible.                      *
         !      ************************************************************

         IF (NF == 1) THEN
            CALL verase
         ELSE IF (CLine(IBf(2):IBf(2)) == "G") THEN
            CALL verasg
         ELSE IF (CLine(IBf(2):IBf(2)) == "P") THEN
            CALL chrwt(IDsp, char(12), 1)
         ELSE IF (CLine(IBf(2):IBf(2)) == "T") THEN
            !        CALL VSET ( 'TEK', '----' )
            !        CALL SEGVIS(IDSP,-1,'OFF')
            !        CALL CHRWT (IDSP, CHAR(27)//CHAR(12), 2)
            !        CALL VSET ( 'ANSI', '----' )
         END IF
         GOTO 800
      ELSE IF (IMatch == 16) THEN
         !      ************************************************************
         !      *    W A I T                                               *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE WAIT       *
         !      *    COMMAND.  WHEN THE USER SPECIFIES THE WAIT COMMAND,   *
         !      *    THE SUBROUTINE SIMPLY UTILIZES THE WAIT SUBROUTINE.   *
         !      ************************************************************

         itim = intgr(CLine, IBf(2), ILf(2), istx)
         CALL waits(float(itim))
         GOTO 800
      ELSE IF (IMatch == 17) THEN

         !      ************************************************************
         !      *    P A U S E                                             *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE PAUSE      *
         !      *    COMMAND.  PAUSE WAITS FOR INPUT FROM THE LFN THAT     *
         !      *    IS ASSOCIATED WITH THE TERMINAL.  THE INPUT MUST      *
         !      *    BE A RETURN IN ORDER FOR THE PROGRAM TO CONTINUE.     *
         !      *    THE INPUT COULD BE FROM THE KEYBOARD (OR TABLET?).    *
         !      ************************************************************

         ! ------ Make PAUSE work the same way as KBLINE, except
         ! ------ Always trash what is entered at the keyboard
         ! ------ This will let PAUSE use timeout and other features

         !     SET LKBLIN ON AND GO TO 8000

         LKblin = .TRUE.
         LTeach = .FALSE.
         LPauz = .TRUE.
         ! ------
         LMov = .TRUE.
         LPmt = .TRUE.
         IF (lcopts(copt, "H")) THEN
            LPmt = .FALSE.
            LMov = .FALSE.
         END IF
         IF (lcopts(copt, "P")) LPmt = .TRUE.

         !      ************************************************************
         !      *    /  AND  *                                             *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE EXISTS TO KEEP THE     *
         !      *    LOGICAL STRUCTURE OF CLIST INTACT.  THE FOLLOWING     *
         !      *    THREE LINES SHOULD NEVER BE EXECUTED SINCE BOTH THE   *
         !      *    / AND THE * HAVE BEEN IDENTIFIED AND DEALT WITH AS    *
         !      *    SPECIAL COMMAND CASES.  SINCE CLIST CONTAINS ALL OF   *
         !      *    THE COMMANDS RECOGNIZED BY PREAD AND PRINTED OUT WITH *
         !      *    THE ? COMMAND, THE COMMANDS / AND * WERE LEFT IN      *
         !      *    CLIST.                                                *
         !      *              '/'  ===>  DENOTES AN OPCOM COMMAND         *
         !      *              '*'  ===>  DENOTES A COMMENT (=IGNORE)      *
         !      ************************************************************

         !      ************************************************************
         !      *    MACRO                                                 *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'MACRO'    *
         !      *    COMMAND.  THIS COMMAND IS IDENTICAL IN FUNCTION TO    *
         !      *    THE 'RUN' COMMAND AND WAS ADDED TO ENHANCE USER-      *
         !      *    FRIENDLINESS.                                         *
         !      ************************************************************

         GOTO 800
      ELSE IF (IMatch == 18) THEN
         GOTO 800
      ELSE IF (IMatch == 19) THEN
         GOTO 800
      ELSE IF (IMatch == 20) THEN
      ELSE IF (IMatch == 21) THEN

         !      ************************************************************
         !      *   E D I T                                                *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE EDIT        *
         !      *   COMMAND.  THROUGH EDIT THE USER CAN ADD A NEW MACRO,   *
         !      *   CHANGE AN EXISTING MACRO, OR DELETE A MACRO.           *
         !      ************************************************************

         IF (LLearn) THEN
            WRITE(IDsp, *) "CANNOT PERFORM AN EDIT COMMAND WHILE A LEARN" // " IS IN PROGRESS"
            GOTO 800
         ELSE IF (LMinus) THEN
            WRITE(IDsp, *) "Invalid PREAD command"
            LMinus = .FALSE.
            GOTO 800
         ELSE IF (NF <= 1) THEN
            WRITE(IDsp, *) "MUST SUPPLY MACRO NAME"
            GOTO 800
         ELSE IF ((NF > 2) .OR. (ILf(2) > 8)) THEN
            WRITE(IDsp, *) "MACRO NAME MUST BE 1-8 ALPHANUMERIC CHARACTERS"
            GOTO 800
         ELSE IF (IDt(2) == 3) THEN
            WRITE(IDsp, *) "MACRO NAME MUST NOT BE ENCLOSED IN QUOTES"
            GOTO 800
         END IF
         CNamac = "        "
         CNamac = CLine(IBf(2):(IBf(2) + ILf(2) - 1))
         CALL upcase(CNamac)

         CALL pedit
         GOTO 800
      ELSE IF (IMatch == 22) THEN

         !      ************************************************************
         !      *    SCREEN                                                *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'SCREEN'   *
         !      *    COMMAND.  THIS COMMAND IS BRINGS UP A SCREEN TYPE     *
         !      *    SELECTION MODE FOR FEEDING ONE OR MORE LINES TO       *
         !      *    A PROGRAM.                                            *
         !      ************************************************************

         LVscn = .FALSE.
         LIscn = .FALSE.
         IF (lcopts(copt, "V")) LVscn = .TRUE.
         IF (lcopts(copt, "I")) LIscn = .TRUE.
         IF (IScn == -1) GOTO 800
         OPEN(UNIT = IScn, FILE=CScnfl, STATUS="OLD", IOSTAT=iz)
         IF (iz/=0) THEN
            WRITE(IDsp, 99008) CScnfl, iz
            99008 FORMAT(/" PREAD Error - Screen file not valid: ", a, 2X, i8/)
            GOTO 800
         END IF

         !-------
         IF (leq) THEN

            REWIND IScn
            IF (NF <= 1) THEN
               DO
                  READ(IScn, 99001, END=800) CLine
                  CALL chrlnb(CLine, nc)
                  IF (CLine(1:8) == "#SCREEN ") WRITE(IDsp, 99015) CLine(1:nc + 1)
               END DO
            END IF
            CNamac = CLine(IBf(2):(IBf(2) + ILf(2) - 1))
            CALL upcase(CNamac)
            DO
               READ(IScn, 99001, END=10) CLine
               IF (CLine(1:8) == "#SCREEN ") THEN
                  istart = (nindx(CLine(8:), " ") + 7)
                  iend = (index(CLine(istart:), " ") + istart - 1)
                  IF (CLine(istart:iend) == CNamac) THEN
                     DO
                        CALL chrlnb(CLine, nc)
                        WRITE(IDsp, 99015) CLine(1:nc + 1)
                        IF (CLine(1:10) == "#ENDSCREEN") GOTO 800
                        READ(IScn, 99001, END=800) CLine
                     END DO
                  END IF
               END IF
            END DO
            10 CALL chrlnb(CNamac, nc)
            WRITE(IDsp, 99009) CNamac(1:nc + 1)
            99009 FORMAT(" Screen ", a, "  NOT found")
            GOTO 800
         ELSE
            !-------
            IF (NF/=2) GOTO 900
            LScn = .TRUE.
            CALL pldscn(CLine(IBf(2):IBf(2) + 7))
            GOTO 800
         END IF
      ELSE IF (IMatch == 23) THEN
         !   ***

         !      ************************************************************
         !      *    KBLINE                                                *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'KBLINE'   *
         !      *    COMMAND.  THIS COMMAND ALLOWS THE ENTRY OF ONE LINE   *
         !      *    ONLY OF INPUT FROM THE KEYBOARD WHILE A MACRO IS IN   *
         !      *    EXECUTION. AFTER THE ENTRY THE MACRO CONTINUES.       *
         !      ************************************************************

         !     SET LKBLIN ON AND GO TO 8000

         LKblin = .TRUE.
         LTeach = .FALSE.
         IF (NF == 2) THEN
            IF (ILf(2) == 1 .OR. ILf(2) == 4) THEN
               LTeach = .TRUE.
               csymb = CLine(IBf(2):IBf(2) + ILf(2) - 1)
            ELSE
               LKblin = .FALSE.
               GOTO 900
            END IF
         END IF

         !     check if KB is requesting to use line input from
         !     screen  "!KB.S"   prompt as input for teach
         !     put last line from CKBLIN in CLINE and loop to top

         IF (lcopts(copt, "S")) THEN
            CLine = CKblin
            LKblin = .FALSE.
            CYCLE
         END IF

         LMov = .TRUE.
         LPmt = .TRUE.
         IF (lcopts(copt, "H")) THEN
            LPmt = .FALSE.
            LMov = .FALSE.
         END IF
         IF (lcopts(copt, "P")) LPmt = .TRUE.
         GOTO 800
      ELSE IF (IMatch == 24) THEN

         !      ************************************************************
         !      *    PRINT                                                 *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'PRINT'    *
         !      *    COMMAND.  THIS COMMAND ALLOWS A LINE TO BE DISPLAYED  *
         !      *    TO THE USER MUCH LIKE A COMMENT. THIS DIFFERS FROM    *
         !      *    COMMENT IN THAT IT WILL ALWAYS PRINT.                 *
         !      ************************************************************

         IF (lcopts(copt, "C")) THEN
            ! ------ Here for PRINT.C request
            ! ------ Format:  PRINT.C r, c, "Message to be printed"
            ! ------ Note: Must have exactly 4 fields on line ("'s are required)
            ! ------
            ! ------ If r, or c are unsigned, do absolute screen coordinate move
            ! ------ If signed, do relative move
            ! ------
            IF (NF/=4) GOTO 900
            ctmp = CLine(IBf(2):ief(2))
            IF (ctmp(1:1) == "+") THEN
               ibias = 2000
            ELSE IF (ctmp(1:1) == "-") THEN
               ibias = 1000
               ctmp(1:1) = "0"
            ELSE
               ibias = 0
            END IF
            READ(ctmp, "(BN,I6)", ERR=900) irow
            irow = irow + ibias
            ctmp = CLine(IBf(3):ief(3))
            IF (ctmp(1:1) == "+") THEN
               ibias = 2000
            ELSE IF (ctmp(1:1) == "-") THEN
               ibias = 1000
               ctmp(1:1) = "0"
            ELSE
               ibias = 0
            END IF
            READ(ctmp, "(BN,I6)", ERR=900) icol
            icol = icol + ibias
            CALL vmovcr(irow, icol)
            IF (ILf(4) > 0) CALL chrwt(IDsp, CLine(IBf(4):ief(4)), ILf(4))
         ELSE
            CALL chrlnb(CLine(1:80), n)
            IF (n <= IBf(1) + ILf(1)) n = IBf(1) + ILf(1)
            WRITE(IDsp, 99010) CLine(IBf(1) + ILf(1):n)
            99010 FORMAT(1X, a)
         END IF

         GOTO 800
      ELSE IF (IMatch == 25) THEN

         !      ************************************************************
         !      *    DISPLAY, LIST                                         *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'DISPLAY'  *
         !      *    AND 'LIST' COMMANDS.  THESE COMMANDS DISPLAY          *
         !      *    PORTIONS OF A FILE.                                   *
         !      ************************************************************

         CALL pdisp("DISP", copt, LMinus)
         GOTO 800
      ELSE IF (IMatch == 26) THEN
         CALL pdisp("DISP", copt, LMinus)
         GOTO 800
      ELSE IF (IMatch == 27) THEN

         !      ************************************************************
         !      *    FIND                                                  *
         !      *                                                          *
         !      *    THIS SECTION OF THE SUBROUTINE HANDLES THE 'FIND'     *
         !      *    COMMAND.  THIS COMMAND SEARCHES A FILE FOR A STRING,  *
         !      *    THEN DISPLAY A PORTION OF THE FILE WHERE THE STRING   *
         !      *    IS FOUND.                                             *
         !      ************************************************************

         CALL pdisp("FIND", copt, LMinus)

         !     !IJOB jobfile, password

         !     IF (NF.LE.1) THEN
         !     WRITE (IDSP,*)'No Job-File Name follows IJOB command!'
         !     GO TO 8000
         !     ENDIF

         !     JE = IBF(2) + ILF(2) - 1
         !     IF (NF.EQ.2) THEN
         !     CALL CIJOBE (CLINE(IBF(2):JE), ' ', IERR)
         !     ELSE
         !     JE2 = IBF(3) + ILF(3) - 1
         !     CALL CIJOBE (CLINE(IBF(2):JE), CLINE(IBF(3):JE2), IERR)
         !     ENDIF
         !     IF (IERR.NE.0) THEN
         !     WRITE (IDSP, 2710) IERR
         !2710 FORMAT (/' Unable to submit job!',/' Harris Error Code:',I6,/)
         !     ELSE
         !     WRITE (IDSP, 2720) CLINE(IBF(2):JE)
         !2720 FORMAT (' Job File ',A,' Submitted.')
         !     ENDIF
         GOTO 800
      ELSE IF (IMatch == 28) THEN
         GOTO 800
      ELSE IF (IMatch == 29) THEN

         !     - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -

         !     INPUT

         !       This routine is intended to facilitate the addition of special
         !     feature requests, notably SELECT5.  INPUT has two modes: OPTION
         !     which is similar to chaining, FILE where a temporary file is
         !     specified which is loaded into the MACRO BUFFER.

         !     !INPUT OPTION=SELECT (<catalog unit>,<scratch macro file>)
         !     !INPUT FILE=<scratch macro file>

         IF (NF > 2) THEN
            cmode = CLine(IBf(2):IBf(2) + ILf(2) - 1)
            CALL upcase(cmode)

            !       * removed due to lack of use - necessary for SELECT 5 *

            !       IF (INDEX ('OPTION', CMODE(1:ILF(2))) .NE. 0) THEN
            !         CALL PINPUT (1,CLINE (IBF(3):))
            !       ELSE IF (INDEX ('FILE', CMODE(1:ILF(2))) .NE. 0) THEN
            !         CALL PINPUT (2,CLINE (IBF(3):IBF(3)+ILF(3)-1))
            !       ELSE
            WRITE(IDsp, 99011) cmode(1:ILf(2))
            99011 FORMAT(" INPUT option ", a, " not recognized.")
            !       ENDIF
         END IF

         !     - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
         !     XX - Command not in use

         GOTO 800
      ELSE IF (IMatch == 30) THEN
         GOTO 900
      ELSE IF (IMatch == 31) THEN

         !     SET Command to set various options

         ! ------
         ! ------
         ! ------ Check for STATUS option
         ! ------
         ! ------
         ! ------
         ! ------ Check for STTY option
         ! ------
         !     ELSE IF ( CLINE(IBF(2):IEF(2)) .EQ. 'STTY' ) THEN
         !     IF ( NF .LT. 4 ) THEN
         !     IBF(4) = IEF(3) + 1
         !     IEF(4) = IBF(4)
         !     CLINE (IBF(4):IEF(4)) = CHAR ( 0 )
         !     ENDIF
         !     CALL STTY ( IKB, 'SET', CLINE(IBF(3):IEF(3)),
         !    *     CLINE(IBF(4):IEF(4)), IST )
         !     IF ( IST .NE. 0 ) GO TO 9000
         ! ------
         ! ------ Check for TERMINAL option
         ! ------
         !     ELSE IF ( CLINE(IBF(2):IEF(2)) .EQ. 'TERMINAL' ) THEN
         !     IF ( CLINE(IBF(3):IEF(3)) .EQ. 'TYPE' ) THEN
         !     CALL SSTRRG ( 'STM', CLINE(IBF(4):IEF(4)), ILF(4), IST )
         ! ------ Now re-initialize ANSI characteristics of terminal
         !     CALL VINIT ( -1 )
         !     ENDIF
         ! ------
         ! ------ BAD REQUEST !!!!!!
         IF (CLine(IBf(2):ief(2))/="STATUS") GOTO 900
         ! ------
         IF (CLine(IBf(4):ief(4)) == "ON") THEN
            ltmp = .TRUE.
         ELSE IF (CLine(IBf(4):ief(4)) == "OFF") THEN
            ltmp = .FALSE.
         ELSE
            GOTO 900
         END IF

         CALL upcase(CLine(IBf(3):ief(3)))
         IF (CLine(IBf(3):ief(3)) == "MACRO") THEN
            LMacro = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "MENU") THEN
            LMenu = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "ECHO") THEN
            LEcho = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "FUNCTION") THEN
            LFun = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "LEARN") THEN
            LLearn = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "LOG") THEN
            LLog = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "AUTOSCREEN") THEN
            LAuto = ltmp
         ELSE IF (CLine(IBf(3):ief(3)) == "BREAK") THEN
            IF (ltmp) THEN
               !     CALL BRKON
               !     CALL BRKOFF
            END IF
         ELSE
            GOTO 900
         END IF

         GOTO 800
      ELSE IF (IMatch == 32) THEN

         !     GET Command to get various options

         ! ------
         csymb = CLine(IBf(4):ief(4))
         ! ------
         ! ------ Check for STATUS option
         ! ------
         ! ------
         ! ------ Check for STTY option
         ! ------
         !     ELSE IF ( CLINE(IBF(2):IEF(2)) .EQ. 'STTY' ) THEN
         !     CALL STTY ( IKB, 'GET', CLINE(IBF(3):IEF(3)),
         !    *     CMESS, IST )
         !     IF ( IST .NE. 0 ) GO TO 9000
         !     CLINE = CMESS
         ! ------
         ! ------ ELSE BAD REQUEST 111111
         IF (CLine(IBf(2):ief(2))/="STATUS") GOTO 900
         ! ------
         DO i = 1, 7
            cresp(i) = "OFF"
         END DO

         IF (LMacro) cresp(1) = "ON"
         IF (LMenu) cresp(2) = "ON"
         IF (LEcho) cresp(3) = "ON"
         IF (LFun) cresp(4) = "ON"
         IF (LLearn) cresp(5) = "ON"
         IF (LLog) cresp(6) = "ON"
         IF (LAuto) cresp(7) = "ON"

         CALL upcase(CLine(IBf(3):ief(3)))
         IF (CLine(IBf(3):ief(3)) == "MACRO") THEN
            CLine = cresp(1)
         ELSE IF (CLine(IBf(3):ief(3)) == "MENU") THEN
            CLine = cresp(2)
         ELSE IF (CLine(IBf(3):ief(3)) == "ECHO") THEN
            CLine = cresp(3)
         ELSE IF (CLine(IBf(3):ief(3)) == "FUNCTION") THEN
            CLine = cresp(4)
         ELSE IF (CLine(IBf(3):ief(3)) == "LEARN") THEN
            CLine = cresp(5)
         ELSE IF (CLine(IBf(3):ief(3)) == "LOG") THEN
            CLine = cresp(6)
         ELSE IF (CLine(IBf(3):ief(3)) == "AUTOSCREEN") THEN
            CLine = cresp(7)
         ELSE
            GOTO 900
         END IF

         LTeach = .TRUE.
         CYCLE
      ELSE IF (IMatch == 33) THEN

         !------ !IF

         iflevl = iflevl + 1
         lifdon = .FALSE.
         GOTO 600
      ELSE IF (IMatch == 34) THEN
         GOTO 600
      ELSE IF (IMatch == 35) THEN

         !------ !ELSE

         IF (lifdon) THEN

            !----- Come here to eat macro lines searching for !ENDIF

            iwaste = 0
            GOTO 700
         ELSE
            lifdon = .TRUE.
            GOTO 800
         END IF
      ELSE IF (IMatch == 36) THEN
         !------

         !------ !ENDIF

         !     WRITE(*,*) ' IFLEVL, LIFDON @ ENDIF ', IFLEVL, LIFDON
         iflevl = iflevl - 1
         lifdon = .TRUE.
         !     WRITE(*,*) ' IFLEVL, LIFDON @ ENDIF ', IFLEVL, LIFDON
         IF (iflevl < 0) THEN
            iflevl = 0
            GOTO 900
         END IF

         GOTO 800
      ELSE

         !      ************************************************************
         !      *   M E N U                                                *
         !      *                                                          *
         !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE MENU        *
         !      *   COMMAND.  FIRST THE NAME OF THE MENU IS DETERMINED     *
         !      *   AND THEN THE SUBROUTINE PRDMEN IS CALLED (PREAD MENU). *
         !      ************************************************************

         !     CHECK TO SEE IF A VALID TABLET IS AVAILABLE

         IF (IMen == -1) GOTO 800
         IF (.NOT.LTabex) THEN
            WRITE(IDsp, 99012)
            99012 FORMAT(/" ERROR - MENU CAN NOT BE USED WITH INVALID TABLET"/ &
                  " RETURN TO JCL AND SET THE  #GIN  REGISTER TO: " &
                  /" 4014  S13F T18F T20F T06I"/)
            GOTO 800
         END IF

         IF (leq) THEN
            REWIND IMen
            DO
               READ(IMen, 99001, END=800) CLine
               IF (CLine(1:5) == CList(4)(1:5)) THEN
                  CALL chrlnb(CLine, nc)
                  WRITE(IDsp, 99015) CLine(1:nc + 1)
               END IF
            END DO
         ELSE IF (LMinus .OR. (NF <= 1)) THEN
            LMenu = .FALSE.
            IF (.NOT.(LMinus)) LMenu = .TRUE.
            GOTO 800
         ELSE
            LMenu = .FALSE.
            CNamen = (CLine(IBf(2):(ILf(2) + IBf(2) - 1)))
            IF (NF > 2) THEN
               IF (CLine(IBf(3):IBf(3)) == "R") LRgmen = .TRUE.
               IF (CLine(IBf(3):IBf(3)) == "D") LDpmen = .TRUE.
            END IF
            IF (NF > 3) THEN
               IF (CLine(IBf(4):IBf(4)) == "R") LRgmen = .TRUE.
               IF (CLine(IBf(4):IBf(4)) == "D") LDpmen = .TRUE.
            END IF
            !        CALL PRDMEN(CNAMEN,ISTMEN)
            IF (DIe) GOTO 800
            IF (istmen/=0) GOTO 900
            IF (.NOT.(LMinus)) THEN
               LMenu = .TRUE.
               CALL chrlnb(CNamen, nc)
               WRITE(IDsp, 99013) CNamen(1:nc + 1)
               99013 FORMAT(/1X, a, 2X, "IS NOW ACTIVE  ")
               WRITE(IDsp, *) " ENTER OPTION FROM MENU "
            END IF
            GOTO 800

            !      ************************************************************
            !      *   R U N                                                  *
            !      *                                                          *
            !      *   THIS SECTION OF THE SUBROUTINE HANDLES THE RUN COMMAND.*
            !      *   FIRST THE NAME OF THE MACRO TO BE RUN IS DETERMINED,   *
            !      *   THEN THE SUBROUTINE PLDMAC IS CALLED (PRE-READ LOAD    *
            !      *   MACROS).                                               *
            !      ************************************************************

         END IF

         !   ***
         !   ***
         !   ** THESE ARE THE LINES THAT HANDLE THE
         !   ** INTERRUPT CALL.
         !   ***
         LMacro = .FALSE.
         IMacp = IMXMCP
         !   ***
         !   ***
         !   ** IF NO JUMP LOCATION, TRY A RETURN AND HOPE FOR THE BEST
         !   ***
         IF (JUmp == 0) GOTO 800
      END IF
      !   ***
      !   ***
      !   ** ENABLE CHANGE OF JUMP LOCATION   **  ON HARRIS ONLY
      !   ***
      !     CALL CNTRLX(-4)
      !     CALL CNTRLX(JUMP)
      !     JUMP = 0
      !     CALL CNTRLX(-2)
      !   ***
      !   ***
      !   ** THE COMMAND IS PROCESSED
      !   ***
      IF (leq) THEN

         !     Check that the macro file has been connected
         INQUIRE(UNIT = IMac, OPENED=lopen)
         IF (.NOT.lopen) THEN
            WRITE(IDsp, 99014)
            99014 FORMAT(/, " *** Error:  PREAD Macro File Not Connected ***", /)
            GOTO 800
         END IF

         REWIND IMac
         IF (NF <= 1) THEN
            DO
               READ(IMac, 99001, END=800) CLine
               CALL chrlnb(CLine, nc)
               IF (nc > 1) CALL upcase(CLine(1:nc))
               IF (CLine(1:6) == "MACRO ") WRITE(IDsp, 99015) CLine(1:nc + 1)
            END DO
         END IF
         CNamac = CLine(IBf(2):(IBf(2) + ILf(2) - 1))
         CALL upcase(CNamac)
         DO
            READ(IMac, 99001, END=20) CLine
            CALL upcase(CLine(1:6))
            IF (CLine(1:6) == "MACRO ") THEN
               istart = (nindx(CLine(6:), " ") + 5)
               iend = (index(CLine(istart:), " ") + istart - 1)
               CALL upcase(CLine(istart:iend))
               IF (CLine(istart:iend) == CNamac) THEN
                  DO
                     CALL chrlnb(CLine, nc)
                     WRITE(IDsp, 99015) CLine(1:nc + 1)
                     CALL upcase(CLine(1:9))
                     IF (CLine(1:9) == "ENDMACRO ") GOTO 800
                     READ(IMac, 99001, END=800) CLine
                  END DO
               END IF
            END IF
         END DO
         20 CALL chrlnb(CNamac, nc)
         WRITE(IDsp, 99016) CNamac(1:nc + 1)
         99016 FORMAT(" MACRO ", a, "  NOT FOUND")
      ELSE
         LMacro = .TRUE.
         IF (LMinus) LMacro = .FALSE.
         IF (NF > 1) THEN
            CNamac = CLine(IBf(2):(IBf(2) + ILf(2) - 1))
            CALL upcase(CNamac)
            CALL pldmac(CNamac, istmac)
         END IF
      END IF
      !   ***
      !   ***
      !   ** HANDLE INTERRUPT    ** ON HARRIS ONLY
      !   ***
      !     IF (.NOT. LMINUS) THEN
      !      IF (JUMP .GT. 0) GO TO 8000
      !      JUMP = -1
      !      CALL CNTRLX(JUMP)
      !      CALL CNTRLX($104)
      !      CALL CNTRLX(-3)
      !     ELSE
      !       IF (JUMP .EQ. 0) GO TO 8000
      !       CALL CNTRLX(-4)
      !       CALL CNTRLX(JUMP)
      !       JUMP = 0
      !     END IF
      GOTO 800
   END DO Loop_1_1
   100 READ(IMac, 99001, END=200) C133
   CALL upcase(C133(1:6))
   IF (C133(1:6) == "MACRO ") THEN
      istart = (nindx(C133(6:), " ") + 5)
      iend = (index(C133(istart:), " ") + istart - 1)
      CALL upcase(C133(istart:iend))
      IF (C133(istart:iend) == CNamac) THEN
         !   ***
         !   ***
         !   ** FOUND IT, SO SKIP IT
         !   ***
         j = 1
         DO
            READ(IMac, 99001, END=200) C133
            CALL upcase(C133(1:9))
            IF (C133(1:9) == "ENDMACRO ") THEN
               DO
                  !   ***
                  !   ***
                  !   ** COPY REMAINDER
                  !   ***
                  READ(IMac, 99001, END=200) C133
                  CALL chrlnb(C133, nc)
                  WRITE(ISct, 99001) C133(1:nc + 1)
               END DO
            END IF
         END DO
      END IF
   END IF
   !   ***
   !   ***
   !   ** WRITE LINE
   !   ***
   CALL chrlnb(C133, nc)
   WRITE(ISct, 99001) C133(1:nc + 1)
   GOTO 100
   !   ***
   !   ***
   !   ** CHECK IF NEED TO COPY BACK FROM ISCT TO IMAC
   !   ***
   200 IF (j/=0) THEN
      REWIND ISct
      REWIND IMac
      DO
         READ(ISct, 99001, END=300) C133
         CALL chrlnb(C133, nc)
         WRITE(IMac, 99001) C133(1:nc + 1)
      END DO
   END IF
   !   ***
   !   ***
   !   ** HERE TO ADD NEW ONE AT END
   !   ***
   300 CALL wind(IMac)
   WRITE(IMac, 99017) CNamac
   99017 FORMAT("MACRO ", a)

   GOTO 800
   400 IF (.NOT.(LMinus)) THEN
      istart = nindx(CLinsv(IBf(2) + ILf(2):), " ")
      ! ------ If zero, then only 2 fields, so do zero length function
      IF (istart == 0) THEN
         istart = IBf(2) + ILf(2)
         ilstch = istart + 1
         ilngth = 0
         GOTO 500
      END IF
      ! ------
      istart = istart + IBf(2) + ILf(2) - 1
      IF (istart <= 0) GOTO 900
      CALL chrlnb(CLinsv, ilngth)
      ilngth = ilngth - istart + 1
      ilstch = istart + ilngth - 1
      IF ((CLinsv(istart:istart) == csquot) .OR. (CLinsv(istart:istart) == cdquot) .OR. &
            (CLinsv(ilstch:ilstch) == csquot) .OR. (CLinsv(ilstch:ilstch) == cdquot)) THEN
         IF (CLinsv(istart:istart)/=CLinsv(ilstch:ilstch)) THEN
            WRITE(IDsp, *) " MISMATCHED QUOTE ERROR"
            GOTO 900
         END IF
         istart = istart + 1
         ilngth = ilngth - 2
      END IF
      IF (ilngth > IFUNLN) THEN
         WRITE(IDsp, 99018) IFUNLN, ilngth
         99018 FORMAT(" FUNCTION DEFINITION MUST NOT BE GREATER THAN", i3, &
               " CHARACTERS;  Length:", i4)
         GOTO 900
      END IF
   END IF

   ! ------
   !     IF( LREG ) THEN
   !     IF ( LMINUS ) THEN
   !     REMOVE THIS REGISTER
   !     CALL SSTRRG (CLINSV(IBF(2)+1:IBF(2)+3),CLINSV, 0, IST )
   !     ELSE
   !     SET THIS REGISTER
   !     CALL SSTRRG (CLINSV(IBF(2)+1:IBF(2)+3),CLINSV(ISTART:ILSTCH),
   !    1  ILNGTH, IST)
   !     ENDIF
   ! ------
   !     ELSE
   500 IF (LMinus) THEN
      CALL psetfn(ch1, CLinsv, -1)
   ELSE
      CALL psetfn(ch1, CLinsv(istart:ilstch), ilngth)
   END IF
   ! ------
   !     ENDIF
   GOTO 800
   !     WRITE(*,*) ' IFLEVL, LIFDON @ IF ', IFLEVL, LIFDON
   !------ !ELSEIF
   600 IF (lifdon) THEN
      iwaste = 0
   ELSE IF (NF/=5) THEN
      iwaste = 0
   ELSE
      IF (CLine(IBf(5):ief(5))/="THEN") THEN
         iwaste = 0
         GOTO 700
      ELSE
         !------ Must be valid IF. or ELSEIF command
         IF (CLine(IBf(3):ief(3)) == ".EQ.") THEN
            !------ This is an EQ request
            !------ Watch out for null length field!
            IF (ILf(2) == 0 .AND. ILf(4) == 0) THEN
               !------ Both null OK
               lifdon = .TRUE.
            ELSE IF (ILf(2) == 0 .OR. ILf(4) == 0) THEN

               !------ Eat up lines looking for an ELSEIF or ELSE or ENDIF

               iwaste = 0
               GOTO 650
            ELSE IF (CLine(IBf(2):ief(2)) == CLine(IBf(4):ief(4))) THEN
               !------ Yes found it let it process
               lifdon = .TRUE.
               !------ No didn't find it
            ELSE
               !------ Look for an ELSEIF, or ELSE condition
               iwaste = 0
               GOTO 650
            END IF
            !------

         ELSE IF (CLine(IBf(3):ief(3)) == ".NE.") THEN
            !------ This is an NE request
            !------ Watch out for null length field!
            IF (ILf(2) == 0 .AND. ILf(4) == 0) THEN
               !------ Both null NG
               iwaste = 0
               GOTO 650
            ELSE IF (ILf(2) == 0 .OR. ILf(4) == 0) THEN
               !------ Only one null
               lifdon = .TRUE.
            ELSE IF (CLine(IBf(2):ief(2))/=CLine(IBf(4):ief(4))) THEN
               !------ Yes found it let it process
               lifdon = .TRUE.
               !------ No didn't find it
            ELSE
               !------ Look for an ELSEIF, or ELSE condition
               iwaste = 0
               GOTO 650
            END IF
            !------
         ELSE
            !----- Come here when not an EQ or NE request, search for ENDIF
            iwaste = 0
            GOTO 700
         END IF
         !------
         GOTO 800
      END IF
      650 Loop_1_2: DO
         !------
         IMacp = IMacp + 1
         !     WRITE(*,*)' IMACP,IFLEVL,IWAS,LIFD-',IMACP,IFLEVL,IWASTE,LIFDON
         !     WRITE(*,*) CLBUFM(IMACP)(1:30)
         IF (IMacp > IMXMCP) THEN
            !------ Macro buffer is EMPTY, should not ever happen, but it will!
            WRITE(IDsp, 99019)
            99019 FORMAT(/" Macro line ELSEIF, ELSE, or ENDIF not found"/)
            iflevl = 0
            lifdon = .TRUE.
            IMacp = IMXMCP
            GOTO 900
         ELSE IF (lifdon) THEN
            iwaste = 0
            EXIT Loop_1_2
            !------ Look for !ELSEIF, !ELSE, !ENDIF or !IF so you can match IF-ENDIF
         ELSE IF (CLbufm(IMacp)(1:3) == CSpl(1:1) // "IF") THEN
            iwaste = iwaste + 1
         ELSE IF (CLbufm(IMacp)(1:6) == CSpl(1:1) // "ENDIF") THEN
            IF (iwaste > 0) THEN
               iwaste = iwaste - 1
               CYCLE
            END IF
            IMacp = IMacp - 1
            GOTO 800
         ELSE IF (CLbufm(IMacp)(1:7) == CSpl(1:1) // "ELSEIF") THEN
            IF (iwaste <= 0) THEN
               IMacp = IMacp - 1
               GOTO 800
            END IF
         ELSE IF (CLbufm(IMacp)(1:5) == CSpl(1:1) // "ELSE") THEN
            IF (iwaste <= 0) THEN
               IMacp = IMacp - 1
               GOTO 800
            END IF
         END IF
      END DO Loop_1_2
   END IF
   700 Loop_1_3: DO

      IMacp = IMacp + 1
      !     WRITE(*,*)' IMACP,IFLEVL,IWAS,LIFD ',IMACP,IFLEVL,IWASTE,LIFDON
      !     WRITE(*,*) CLBUFM(IMACP)(1:30)
      !------
      IF (IMacp > IMXMCP) THEN
         !------ Macro buffer is EMPTY, should not ever happen, but it will!
         WRITE(IDsp, 99020)
         99020 FORMAT(/" Macro line ENDIF not found"/)
         iflevl = 0
         lifdon = .TRUE.
         IMacp = IMXMCP
         GOTO 900
         !------ Look for !ENDIF or !IF so you can pair up IF-ENDIF

      ELSE IF (CLbufm(IMacp)(1:3) == CSpl(1:1) // "IF") THEN
         iwaste = iwaste + 1
      ELSE IF (CLbufm(IMacp)(1:6) == CSpl(1:1) // "ENDIF") THEN
         IF (iwaste > 0) THEN
            iwaste = iwaste - 1
            CYCLE
         END IF
         IMacp = IMacp - 1
         EXIT Loop_1_3

         !   ***
         !   ***
         !   ** HERE FOR ALL OPCOM COMMANDS
         !   ***
         !     CALL COPCOM( CLINE( (ILINEP+1):72 ), ISTOPC )
         !   ***
         !   ***
         !   ** CHAIN AND RESET (OPEN) PFILES
         !   ***
         !     WRITE (*,*) ' '
         !     I = SYSTEM(CMESS(1:NMESS)//CHAR(0))
         !     CMESS(NMESS+1:NMESS+1) = CHAR(0)
         !     I = system (CMESS(1:NMESS+1))
         !     TURN OFF TABLET
         !     IF (LMENU) CALL CHRWT (IKB, CTOFF, 3)
         !C    CALL CHAIN3(' ',1,CMESS,NMESS)
         !     CALL CHAIN4(      CMESS      )
         !     TURN ON TABLET
         !     IF (LMENU) CALL CHRWT (IKB, CTON, 5)
         !     CALL ROUTINE PITAB TO SET TABLET TYPE
         !     CALL PITAB
         !     IF(CTRMTY.EQ.'ASY') THEN
         !     CALL STTY(IDSP,'SET','PROMPT',CTPRM,IST)
         !     ENDIF
         !     IF (I.NE.0) THEN
         !     WRITE (*,*) ' Unable to execute! '
         !     ELSE
         !     WRITE (*,*) ' Returned. '
         !     ENDIF
      END IF
   END DO Loop_1_3

   800 RETURN
   !   ***
   !   ***
   !   ** CHECK FOR REDFINING ESC CHAR
   !   ***
   900 WRITE(IDsp, 99021)
   99021 FORMAT(" Invalid PREAD command")
   GOTO 800
   99001 FORMAT(a)
   99015 FORMAT(1X, a)

END SUBROUTINE pcdlin
