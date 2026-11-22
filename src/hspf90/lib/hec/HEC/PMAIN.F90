SUBROUTINE pmain(Iscrt, Clin1, Clin2, Ientry)
   IMPLICIT NONE
   INCLUDE 'PINT.H'
   INCLUDE 'PCHAR.H'
   INCLUDE 'PNUMS.H'
   INCLUDE 'PFILES.H'
   INCLUDE 'PLFLAG.H'
   INCLUDE 'PERROR.H'
   INCLUDE 'PTAB.H'
   !
   ! COMMON variable declarations
   !
   LOGICAL :: DIe, LBoot, LFtime, LPsetp, LTabex
   COMMON /die / DIe
   COMMON /gtline/ LBoot, LFtime
   COMMON /plset / LPsetp
   COMMON /tabexi/ LTabex
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iscrt
   CHARACTER(*), INTENT(INOUT) :: Clin1
   CHARACTER(*), INTENT(OUT) :: Clin2
   INTEGER, INTENT(OUT) :: Ientry
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: cname
   INTEGER :: ifg, istat, loop, nc
   LOGICAL :: lentr2, lentrc, lentry, leof
   LOGICAL, SAVE :: lfirst, lpread
   EXTERNAL anread, chrfil, chrlnb, getnam, pcdlin, perr, pexlin, pgtlin, pldfun, vansi, wind
   !
   ! End of declarations
   !

   !        THIS IS THE MAIN ENTRY TO THE PREAD CAPABILITY.
   !        TO USE THIS ROUTINE ALL READ STATEMENTS THAT ARE
   !        TO BE AFFECTED MUST BE PRECEDED BY A CALL TO PREAD.
   !        THE PARAMETER IN THE CALL MUST BE THE SAME UNIT
   !        NUMBER AS APPEARS IN THE READ STATEMENT. THIS UNIT
   !        SHOULD BE SET BY THE USER TO A VARIABLE CONTAINING
   !        THE NUMBER OF THE NORMAL INPUT STREAM.  THIS VALUE
   !        WILL BE ALTERED DURING THE FIRST CALL TO PREAD.

   !        THE FOLLOWING FILES AND UNITS ARE THE DEFAULT:
   !          ISCT=30    USED FOR UPDATING VARIOUS FILES AND MAY
   !                     USED AS THE SCRATCH UNIT REQUIRED ABOVE.
   !          IFUN=31   FUNCTION FILE   DEFAULT-GENFUN
   !          IMAC=32   MACRO FILE      DEFAULT-GENMAC
   !          IMEN=33   MENU FILE       DEFAULT-GENMEN
   !          ILOG=34   LOG  FILE       DEFAULT-GENLOG

   !          EXAMPLE:

   !          -BEFORE USING PREAD-
   !                      ......
   !                      ......
   !      READ(5,20)A,B,C
   !                      ......
   !                      ......

   !          -AFTER ADDING PREAD-
   !                      ......
   !                      ......
   !      INPUT=5
   !      CALL ATTACH (INPUT, 'INPUT', STDIN,     ' ', CINFIL, ISTAT)
   !      CALL ATTACH (IOUTP, 'OUTPUT, STDOUT,    ' ', COUFIL, ISTAT)

   !      CALL PTTACH (30, 'SCRATCH', 'SCRATCH1', ' ', CSCRFL, ISTAT)
   !      CALL PTTACH (31, 'FUNFILE', 'GENFUN',   ' ', CFUNFL, ISTAT)
   !      CALL PTTACH (32, 'MACFILE', 'GENMAC',   ' ', CMACFL, ISTAT)
   !      CALL PTTACH (33, 'MENFILE', 'GENMEN',   ' ', CMENFL, ISTAT)
   !      CALL PTTACH (34, 'LOGFILE', 'GENLOG',   ' ', CLOGFL, ISTAT)
   !      CALL ATTEND
   !                      ......
   !                      ......
   !      CALL PREAD(INPUT)
   !      READ(INPUT,20)A,B,C
   !                      ......
   !                      ......

   !        NOTES:
   !          -- AT THE END OF THE USER'S PROGRAM THE SUBROUTINE
   !             'PEND' MUST BE CALLED.  PEND CLOSES ALL FILES
   !             OPENED BY PREAD AND ALSO RESETS THE SYSTEM'S
   !             PROMPT.
   !          -- THE PROGRAMMER DOES NOT NEED TO OPEN THE FILES
   !             ONCE THEY HAVE BEEN ASSIGNED USING THE ATTACH
   !             CALL (ATTACH TAKES CARE OF OPENING THE FILES).
   !          -- THE LAST CALL TO ATTACH SHOULD CONTAIN THE
   !             STRING 'ENDATTACH' IN THE DEFAULT SETTING
   !             POSITION.

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PERROR
   !ADD C.PTAB

   DATA lfirst, lpread/2*.TRUE./

   lentrc = .FALSE.
   lentry = .FALSE.
   lentr2 = .FALSE.
   CLine = " "

   !     IF PATTACH WAS NEVER CALLED USE OLD FILE NUMBERS

   IF (.NOT.LPatt) THEN
      ISct = 30
      CALL getnam(ISct, CSctfl, istat)
      IFun = 31
      CALL getnam(IFun, CFunfl, istat)
      CLOSE(UNIT = IFun)
      IMac = 32
      CALL getnam(IMac, CMacfl, istat)
      LMacop = .TRUE.
      IMen = 33
      CALL getnam(IMen, CMenfl, istat)
      CLOSE(UNIT = IMen)
      ILog = 34
      CALL getnam(ILog, CLogfl, istat)
      CLOSE(UNIT = ILog)
      IScn = 35
      CALL getnam(IScn, CScnfl, istat)
      CLOSE(UNIT = IScn)
      LPatt = .TRUE.
   END IF

   !     Goto the proper locations for entry points

   IF (Ientry == 1) THEN
      lentry = .TRUE.
      CLine = Clin1
      GOTO 200
   ELSE IF (Ientry == 2) THEN
      lentr2 = .TRUE.
      INchr = len(Clin1)
      CLine = Clin1
      GOTO 200
   ELSE IF (Ientry == 3) THEN
      lentrc = .TRUE.
      Ientry = len(Clin1)
   END IF

   IF (ISct == -1) THEN
      !        WRITE (3,*) ' ERROR - PREAD NEEDS A SCRATCH UNIT'//
      !    +  ' ATTACHED USING PTTACH'
      WRITE(6, *) " ERROR - PREAD NEEDS A SCRATCH UNIT" // " ATTACHED USING PTTACH"
      STOP
   END IF
   CALL chrfil(CTprm(1:9), char(0))
   DIe = .FALSE.
   !   ***
   !   ***
   !   ** CHECK FOR NEGATIVE ISCRT. IF YES CALL PLDFUN ONLY
   !   ***
   IF (Iscrt < 0) THEN
      CALL pldfun(istat)
      !     CREG='XXX'
      !     CALL GSTRRG ('SFN',CREG,NREG,ISTAT)
      !     IF(CREG(1:3).EQ.'OFF') THEN
      !     LFUN = .FALSE.
      !     ELSE
      !     LFUN = .TRUE.
      !     ENDIF
      RETURN
      !   **********************
      !   ***
      !   ** CHECK IF FIRST TIME PREAD CALLED
      !   ***
   ELSE IF (lfirst) THEN
      !     CALL PBLOCK
      !   ***
      !   ***
      !   ** CALL THE CONTIGENCY RETURN AND SAVE AND CHANGE SYSTEM PROMT
      !   ** TO ALL NULLS
      !   ***
      !     CALL CRTN(PERR,1)
      !     May not need this call (is ctrmty used elsewhere?)  Bill Charley
      !     CALL TRMTYP(IKB,CTRMTY)

      !     CALL PITAB
      IKb = Iscrt
      CALL vansi(IDsp)
      !     CALL VINIT (IDSP)
      lfirst = .FALSE.
      !   ***
      !   ***
      !   ** CHECK IF THIS IS RUNNING FROM A FILE (IJ OR JS)
      !   ***
      LKeyb = .FALSE.
      CALL getnam(IKb, cname, ifg)
      IF (cname(1:4) == "CON ") LKeyb = .TRUE.
      IF (cname(1:5) == "STDIN") LKeyb = .TRUE.
   END IF
   !     IF (CNAME(1:5).EQ.'stdin') LKEYB = .TRUE.
   !     IF (IFG.NE.0) LKEYB = .TRUE.
   !   **********************
   !   ***
   !   ***
   !   ** CHECK TO SEE IF USER IS ACCESSING PREAD'S CAPABILITIES
   !   ***
   100 IF (.NOT.lpread) THEN
      DO
         !   ***
         !   ***
         !   ** USER NOT ACCESSING PREAD CAPABILITIES
         !   ***
         IF (.NOT.LKeyb) READ(IKb, 99003) CLine
         IF (LKeyb) THEN
            INchr = 132
            CALL anread(IKb, CPromt, NPromt, CLine, INchr)
            CLine(INchr + 1:) = " "
         END IF
         IF (CLine(1:1)/=CSpl(1:1)) GOTO 400

         IF (CLine(2:4) == "JCL") THEN

            LCmd = .FALSE.
            IF ((CLine(1:1) == CSpl(1:1)) .OR. LPauz .OR. LTeach) CALL pcdlin
            IF (DIe) RETURN
         ELSE
            WRITE(6, 99001)
            99001 FORMAT(" THE PREAD MODE HAS BEEN SET IN AN INOPERATIVE STATUS!")
         END IF
      END DO
   ELSE
      CALL pgtlin(leof)
      IF (DIe) RETURN
      IF (leof) THEN
         CLine(1:4) = "EOF "
         GOTO 400
      END IF
   END IF
   !   ***
   !   ** ENTRY PREAD1 FORCES PREAD TO ACT AS IF THE USER HAS TYPED
   !   ** IN CLIN1
   !   ***
   !   ***
   !   ** ENTRY PREAD2 EXPANDS FUNCTION CHARACTERS IN CLIN1,
   !   ** THEN RETURNS EXPANDED LINE IN CLIN2
   !   ***

   !   ***
   !   ***
   !   ** SAVE LINE AND SET 'LINE TOO BIG' FLAG EQUAL TO FALSE.
   !   ***
   200 CLinsv = CLine
   LTobig = .FALSE.
   loop = 0
   Loop_1_1: DO
      loop = loop + 1
      !   ***
      !   ***
      !   ** LIMIT SUBSD IN CASE OF RECURSION AND CHECK IF LINE HAS REACHED
      !   ** THE POINT WHERE IT IS TOO BIG.
      !   ***
      IF (loop > 50) EXIT Loop_1_1
      IF (LTobig) THEN
         WRITE(IDsp, 99002) "WARNING: FUNCTION EXPANDED BEYOND BUFFER LENGTH"
         WRITE(IDsp, 99002) "         (LINE TRUNCATED TO 132 CHARACTERS)    "
         EXIT Loop_1_1
      END IF
      !   ***
      !   ***
      !   ** DO FUNCTION SUBSITIUTION ON LINE IF NECESSARY
      !   ***
      CALL pexlin
      IF (DIe) RETURN
      !   ***
      !   ***
      !   ** IF NO SUBS DONE LINE IS CLEAN SO GO ON
      !   ***
      IF (LClean) EXIT Loop_1_1
   END DO Loop_1_1
   !   ***
   !   ***
   !   ** PASS LINE TO PROGRAM
   !   ***

   IF (lentr2) THEN
      Clin2 = CLine
      RETURN
   END IF

   CALL chrlnb(CLine, nc)
   nc = nc + 1
   IF (.NOT.LBecho) THEN
      !     ECHO LINE UNLESS ECHO OFF, OR A PRINT COMMAND
      IF (LEcho .AND. (CLine(1:3)/=CSpl(1:1) // "PR")) WRITE(IDsp, *) CLine(1:nc)
      IF (LLog) WRITE(ILog, *) CLine(1:nc)
   ELSE
      IF (LEcho) WRITE(IDsp, *) CPromt(1:NPromt), CLine(1:nc)
      !     IF (LECHO) WRITE(IDSP,220) CPROMT(1:NPROMT)//CLINE(1:NC)
      !     IF (LLOG) WRITE (ILOG,210) CPROMT(1:NPROMT)//CLINE(1:NC)
      IF (LLog) WRITE(ILog, *) CPromt(1:NPromt), CLine(1:nc)
   END IF
   !207  IF (LECHO.AND.(CLINE(1:3).NE.CSPL(1:1)//'PR'))
   !    *  WRITE(IDSP,220) CLINE(1:NC)
   !     IF (LLOG) WRITE (ILOG,210) CLINE(1:NC)
   LCmd = .FALSE.
   IF ((CLine(1:1) == CSpl(1:1)) .OR. LPauz .OR. LTeach) CALL pcdlin
   IF (DIe) RETURN
   IF (LLearn) THEN
      IF (.NOT.(LCmd .AND. ((IMatch == 2) .OR. (IMatch == 21)))) THEN
         IF (.NOT.(LCmd .AND. ((IMatch == 1) .OR. (IMatch == 20)))) THEN
            IF (LMacro) GOTO 300
         END IF
         CALL wind(IMac)
         CALL chrlnb(CLinsv, nc)
         WRITE(IMac, 99003) CLinsv(1:nc + 1)
      END IF
   END IF
   300 IF (lentry .AND. LCmd) RETURN
   IF (LCmd) GOTO 100

   400 IF (lentrc) THEN
      CALL chrlnb(CLine, nc)
      Clin1(1:Ientry) = " "
      IF (nc > Ientry) THEN
         Clin1(1:Ientry) = CLine(1:Ientry)
         Ientry = -2
      ELSE IF (nc == 0) THEN
         Ientry = 0
      ELSE IF (CLine(1:4) == "EOF ") THEN
         Ientry = -1
      ELSE
         Ientry = nc
         Clin1(1:nc) = CLine(1:nc)
      END IF
   ELSE
      Iscrt = ISct
      REWIND Iscrt
      CALL chrlnb(CLine, nc)
      IF (CLine(1:4)/="EOF ") WRITE(Iscrt, 99005) CLine(1:nc + 1)
      99005 FORMAT(a)
      ENDFILE Iscrt
      REWIND Iscrt
   END IF
   99004 FORMAT(1X, a)
   RETURN
   99002 FORMAT(1X, a)
   99003 FORMAT(a)

END SUBROUTINE pmain
!     SUBROUTINE PBLOCK
BLOCKDATA pblock
   IMPLICIT NONE
   INCLUDE 'PINT.H'
   INCLUDE 'PCHAR.H'
   INCLUDE 'PNUMS.H'
   INCLUDE 'PFILES.H'
   INCLUDE 'PLFLAG.H'
   INCLUDE 'PTAB.H'
   INCLUDE 'PLINE.H'
   !
   ! COMMON variable declarations
   !
   LOGICAL :: DIe, LTabex
   LOGICAL :: LBoot, LFtime, LPsetp, LTypah
   INTEGER :: NTypah
   COMMON /die / DIe
   COMMON /gtline/ LBoot, LFtime
   COMMON /plset / LPsetp
   COMMON /pntyp / NTypah, LTypah
   COMMON /tabexi/ LTabex
   !
   ! End of declarations
   !

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PNUMS
   !ADD C.PFILES
   !ADD C.PLFLAG
   !ADD C.PTAB
   !ADD C.PLINE

   DATA LRun, LMacro, LMenu, LMinus, LKblin/5*.FALSE./
   DATA LEcho, LLog/.FALSE., .FALSE./
   DATA LPauz, LTeach/2*.FALSE./
   DATA LExpan, LFile, LFun, LClean, LLearn, LCmd, LScn/7*.FALSE./
   !  DATA IKB,IKBA /0,0/
   DATA IKb, IKba/5, 5/
   DATA IIn, IDsp, IDspa/5, 6, 6/
   !  DATA IIN,IDSP,IDSPA /0,3,3/
   DATA IPu/7/
   DATA ILp/6/
   DATA IDig/3/
   DATA IPlot/22/
   DATA IMacp/IMXMCP/
   DATA INwds, INchr/33, 132/
   DATA IMxnch/MAXCHR/
   DATA ISct, IFun, IMac, IMen, ILog, IScn, IHlp/7* -1/
   !  DATA CHLPFL /'SYS*PRDMES  '/
   DATA CHlpfl/"PRDMES.HLP"/
   DATA LMacop/.FALSE./
   DATA LPatt/.FALSE./
   DATA LBecho/.FALSE./
   DATA NPromt/3/
   DATA CPromt/"E>                                                          "/
   DATA JUmp/0/
   DATA CSpl/"! -^"/
   DATA LBoot/.FALSE./, LFtime/.TRUE./
   DATA LPsetp/.FALSE./
   !  In the following list, the 'XX' are for any future commands
   !  DATA CLIST/'RUN','LEARN','ECHO','MENU','KEYBOARD','HARDCOPY',  &
   DATA CList/"RUN", "LEARN", "ECHO", "menu", "KEYBOARD", "hardcopy", "FUNCTION", "JCL", "COED", &
         &"LOG", "TEACH", "?", "CHAIN", "STATUS", "PAGE", "WAIT", "PAUSE", "/", "*", "MACRO", &
         & "EDIT", "SCREEN", "KBLINE", "PRINT", "DISPLAY", "LIST", "FIND", "IJOB", "INPUT", "XX", &
         &"SET", "GET", "IF", "ELSEIF", "ELSEDO", "ENDIF"/
   DATA ILncm/3, 5, 4, 4, 8, 8, 8, 3, 4, 3, 5, 1, 5, 6, 4, 4, 5, 1, 1, 5, 4, 6, 6, 5, 7, 4, 4, 4, &
         & 5, 2, 3, 3, 2, 6, 6, 5/
   DATA NList/NCMD/
   DATA ILeng/8/
   DATA CArrow/"<==="/
   DATA KKey/50/
   DATA CTrmty/"???"/
   DATA LTypah/.FALSE./
   DATA LMov/.TRUE./
   DATA LPmt/.TRUE./
   DATA LAuto/.FALSE./

   !  RETURN
END BLOCKDATA pblock
