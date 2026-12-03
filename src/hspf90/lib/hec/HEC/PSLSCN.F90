SUBROUTINE pslscn(Lresp)
   USE hec_lansi_state, ONLY: &
         LCrt
   USE hec_pchar_state, ONLY: imxmcp, &
         clbufm, &
         cline, &
         ckblin
   USE hec_pint_state, ONLY: inchr, &
         imacp, &
         iscrn, &
         imxmcp
   USE hec_pnums_state, ONLY: ikb, &
         idsp
   USE hec_plflag_state, ONLY: lmacro, &
         lfun, &
         lscn, &
         lauto, &
         lvscn, &
         liscn
   USE hec_pscnch_state, ONLY: cscn, &
         ib
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! COMMON variable declarations
   !
   !
   ! Dummy argument declarations
   !
   LOGICAL, INTENT(OUT) :: Lresp
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: catt, ccr, cdummy, clf, cnatt, cprmta
   CHARACTER(80) :: clatt, cprmt
   CHARACTER(132) :: clinx
   CHARACTER(66), SAVE :: cnm
   CHARACTER(8) :: ctmp
   INTEGER :: i, i901, i901e, i901s, ib19, ib20, ib21, ib22, ib26, ib27, ib28, ib30, icc, ii, im, &
         imc, imr, instat, ipc, ipr, ipstat, is, isatt, itmp, itr, j, jatt, jc, jnchr, jr, k, &
         katt, ml, mlx, n901, nch, nerror, nl, nlx, nmessy, nprmt
   LOGICAL :: labbr, labort, latt, lcasey, lend, lflush, lmessy, lshow, ltmp
   LOGICAL, EXTERNAL :: lbtest
   LOGICAL, SAVE :: lfirst
   EXTERNAL anread, chrblk, chrfl, chrlnb, chrwt, pexlin, pnxtln, pscatt, psfscn, upcase, verase, &
         verasg, vmovcr, vset, waits
   !
   ! End of declarations
   !

   !        This routine write the desired screen to the display
   !        and returns the translated response in CLINE.
   !        If more than one line is associated with the response
   !        the first will be returned in CLINE and the rest will
   !        be written to the macro buffer for subsequent use.

   !       USE OF ARRAY  IB(I,K) WHERE I=ITEM NUMBER BELOW
   !     1       BEGIN BYTE POSITION OF CHAR AREA FOR ENTIRE INFO
   !     2       END
   !     3       BEGIN RELATIVE BYTE POS OF NAME
   !     4       END
   !     5       BEGIN RELATIVE BYTE POS OF SCREEN IMAGE
   !     6       END
   !     7       BEGIN RELATIVE BYTE POS OF TRANSLATE TABLE
   !     8       END
   !     9       BEGIN RELATIVE BYTE POS OF APPEND TABLE
   !     10      END
   !     11      # COLS IN SCREEN IMAGE
   !     12      # ROWS IN SCREEN IMAGE
   !     13      # COLS IN TRANSLATE/APPEND LINES ( ZERO FOR NO REPLY)
   !     14      # TRANSLATE LINES
   !     15      # APPEND LINES
   !     16      TOTAL # BYTES REQ FOR ALL CHAR STORAGE
   !     17      PROMPT CURSOR ROW
   !     18      PROMPT CURSOR COL
   !     19      SCREEN RETENTION PRIORITY
   !     20      FULL SCREEN ERASE FLAG
   !     21      BASE ROW
   !     22      BASE COL
   !     23      MESSAGE CURSOR ROW
   !     24      MESSAGE CURSOR COL
   !     25      ?
   !     26      NUMBER OF ALLOWABLE CONSEQUECTIVE ERRORS
   !     27      INACTIVITY TIMOUT IN SECONDS FOR THIS SCREEN
   !     28      SCREEN DISPLAY LEVEL 0-9
   !     29      # LINES IN ATTMAP AREA, EACH SAME WIDTH AS SCREEN
   !     30      OFFSET POSITION IN ATTMAP LINE FOR ATTRIBUTES

   !        USE OF ARRAY  IC(I)  WHERE  I=ITEM NUMBER BELOW

   !     1       MAX # OF SCREENS SAVED (ONE LESS THAN DIMENSION  KIC)
   !     2       NEXT AVAILABLE SLOT
   !     3       MAX # CHAR IN CHAR AREA CSCN
   !     4       NEXT AVAILABLE CHAR IN CHAR AREA

   !ADD C.PCHAR
   !ADD C.PINT
   !ADD C.PNUMS
   !ADD C.PLFLAG
   !ADD C.PSCNCH

   ! ------

   ! ------

   DATA lfirst/.TRUE./
   ! ------ The following is all 2-char abreviations for control char
   DATA cnm/"NUSHSXEXETEQAKBLBSHTLFVTFFCRSOSIDLD1D2D3D4NKSYEBCNEMSBECFSGSRSUSDT"/

   ccr = char(13)
   clf = char(10)

   cdummy = " "
   LScn = .FALSE.
   Lresp = .TRUE.
   lmessy = .FALSE.
   k = IScrn

   !     CHECK IF AN ABORT IS IN PROGRESS
   !     CALL GSTRRG ( 'SAB', CSAB, ISAB, IS )
   labort = .FALSE.
   !     IF ( IS.EQ.0 .AND. CSAB(1:5).EQ.'ABORT' ) THEN
   !     LABORT = .TRUE.
   !     NERROR = 999
   !     IB(26,K) = 1
   !     CLINE = '#ABORT'
   !     JNCHR = 6
   !     ENDIF
   ! ------
   ! ------ Check for function character occurance in screen
   ! ------ definition line, replace with function value
   ! ------
   ib21 = IB(21, k)
   CALL psfscn(ib21)
   ib22 = IB(22, k)
   CALL psfscn(ib22)
   ib19 = IB(19, k)
   CALL psfscn(ib19)
   ib20 = IB(20, k)
   CALL psfscn(ib20)
   ib26 = IB(26, k)
   CALL psfscn(ib26)
   ib27 = IB(27, k)
   CALL psfscn(ib27)
   ib28 = IB(28, k)
   CALL psfscn(ib28)
   ib30 = IB(30, k)
   CALL psfscn(ib30)
   ! ------
   ! ------ Check if translate count negative - flush typeahead buffer
   lflush = .FALSE.
   IF (IB(14, k) < 0) THEN
      IB(14, k) = abs(IB(14, k))
      lflush = .TRUE.
   END IF

   ! ------ Check if ATTRIBUTES available
   latt = .FALSE.
   IF (IB(29, k) > 0) THEN
      latt = .TRUE.
      catt = char(255)
      jatt = IB(11, k) * IB(12, k)
      katt = IB(1, k) + IB(4, k)
      IF (IB(30, k) == 0) latt = .FALSE.
   END IF

   !     CHECK WHAT LEVEL OF SCREENS TO DISPLAY
   !     CALL GSTRRG ( 'SCN', CSCNRG, NSCNRG, IS )
   !     IF (IS.EQ.0 .AND. CSCNRG(1:6).EQ.'NOSCNS' .AND. NSCNRG.EQ.7) THEN
   !     LSHOW = .FALSE.
   !     READ ( CSCNRG, '(6X,I1)' ,IOSTAT=IERR) INOSCN
   !     IF ( IERR.NE.0 ) LSHOW = .TRUE.
   !     IF ( IB28 .GE. INOSCN ) LSHOW = .TRUE.
   !     ELSE
   lshow = .TRUE.
   !     ENDIF

   !     CHECK IF ONETIME FORCE SCREEN VISABLE OR INVISABLE

   IF (LVscn) THEN
      lshow = .TRUE.
      LVscn = .FALSE.
   END IF

   IF (LIscn) THEN
      lshow = .FALSE.
      LIscn = .FALSE.
   END IF

   !     ERASE GRAPHICS AREA AND DIALOG IF BIT 2 SET (VALUE=4)
   IF (lbtest(ib20, 2)) THEN
      CALL verasg
      CALL waits(0.1)
      CALL vset("ANSI", "----")
      CALL waits(0.1)
      CALL verase
   END IF

   !     ERASE SCREEN IF FLAG SET TO ODD VALUE  1,3,7,F
   IF (lbtest(ib20, 0)) THEN
      CALL waits(0.1)
      CALL vset("ANSI", "----")
      CALL waits(0.1)
      CALL verase
   END IF

   IF (lbtest(ib20, 3)) THEN
      CALL waits(0.1)
      CALL vset("ANSI", "ANSI")
   END IF

   IF (labort) GOTO 300

   !     WRITE SCREEN IMAGE TO DISPLAY

   jc = ib22
   is = IB(1, k) + IB(5, k) - 2 - IB(11, k)
   isatt = IB(1, k) + IB(5, k) + IB(11, k) * IB(12, k) * 2 - 1
   ! ------ Check if null defined attribute exists
   CALL pscatt(cnatt, CScn, isatt, IB(11, k), IB(29, k), -ib30, instat)
   itmp = IB(11, k)
   DO i = 1, IB(12, k)
      jr = ib21 + i - 1
      is = is + IB(11, k)
      IF (instat == 4 .AND. CScn(is + jatt + 1) == cnatt) GOTO 100
      CALL chrblk(clinx)
      DO j = 1, itmp
         IF (latt) clatt(j:j) = CScn(is + j + jatt)
         clinx(j:j) = CScn(is + j)
      END DO
   END DO
   ! ------- Set up for expanding forced function references
   ! ------- within the screen text itself
   ltmp = LFun
   LFun = .FALSE.
   CLine = clinx(1:itmp)
   INchr = itmp
   CALL pexlin
   LFun = ltmp
   clinx = CLine
   CALL chrlnb(clinx, nch)
   IF (lshow) THEN
      CALL vmovcr(jr, jc)
      IF (latt) THEN
         i901s = 1
         i901e = IB(11, k)
         20 DO i901 = i901s, i901e
            IF (clatt(i901:i901)/=catt) THEN
               catt = clatt(i901:i901)
               GOTO 40
            END IF
         END DO
         i901 = i901e + 1
         40 n901 = i901 - i901s
         CALL chrwt(IKb, clinx(i901s:i901), n901)
         IF (i901 <= i901e) THEN
            i901s = i901
            CALL pscatt(catt, CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
            IF (ipstat/=2) GOTO 20
         END IF
      ELSE
         CALL chrwt(IKb, clinx, nch)
         !        CALL CHRWT(IKB,CSCN(IS),IB(11,K))
      END IF
   END IF
   !     REMEMBER THE PROMPT LINE
   100 IF (i == IB(17, k)) THEN
      nprmt = nch
      cprmt = clinx(1:nch)
      cprmta = clatt(IB(18, k):IB(18, k))
   END IF

   !        Strip trailing <CR> from any previous WRITE statement
   !     This is done in anticapation of a FORTRAN READ that will follow
   !     soon in ANREAD.  The WRITE below is only needed for the PC
   !     implementation of ANREAD and may change in the future!
   WRITE(IKb, 99001)
   !13   FORMAT(\)
   99001 FORMAT("+", a)

   !     MOVE CURSOR TO PROMPT LOCATION

   IF (LCrt) THEN
      ipr = 0
      ipc = 1
   ELSE
      ipr = IB(17, k) + ib21 - 1
      ipc = IB(18, k) + ib22 - 1
   END IF

   IF (lshow) CALL vmovcr(ipr, ipc)

   !     NOW GET REPLY
   !     CHECK IF NO REPLIES POSSIBLE (IE IB(13,K).LE.0)
   IF (IB(13, k) <= 0) THEN
      Lresp = .FALSE.
      RETURN
   END IF

   nerror = 0

   !     SET UP INACTIVITY TIME OUT IF NECESSARY
   !     IF ( IB27 .GT. 0 ) THEN
   !     WRITE(CREG,123) IB27
   !123  FORMAT(I6)
   !     CALL SSTRRG ( 'SIA', CREG, 6, IST )
   !     ELSE
   !     Check if old reg setting, and reset to zero
   !     CALL GSTRRG ( 'SIA', CREG, NREG, IST)
   !     IF ( IST .EQ. 0 ) THEN
   !     CREG = '0'
   !     CALL SSTRRG ( 'SIA', CREG, 6, IST)
   !     ENDIF
   !     ENDIF
   ! ------ Check for flush typeahead request
   200 IF (lflush) CALL chrfl(IKb)
   ! ------ Check if AUTO Mode for screens is on
   IF (LAuto) THEN
      ! ------ Check if there is an #AUTO response defined for this screen

      CLine = "#AUTO"
      INchr = 5
      !     SEARCH TRANSLATE TABLE FOR MATCH
      is = IB(1, k) + IB(7, k) - IB(13, k) - 1 + 2
      loop1030: DO i = 1, IB(14, k)
         is = is + IB(13, k)
         DO ii = 1, INchr
            IF (CScn(is + ii - 1)/=CLine(ii:ii)) CYCLE loop1030
         END DO
         ! ------ Found #AUTO go to response processing area
         ! ------ I know we re-search table there, but don't worry about it!
         GOTO 400
      END DO loop1030
      ! ------ No match - continue
   END IF
   ! ------ AUTO mode not on, go directly to keyboard for response
   IF (latt) CALL pscatt(CScn(katt), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
   IF (.NOT.lshow) THEN
      CALL chrwt(IKb, ccr // clf, 2)
      CALL anread(IKb, cprmt, nprmt, CLine, jnchr)
   ELSE
      CALL vmovcr(ipr, ipc)
      CALL anread(IKb, cdummy, -99, CLine, jnchr)
   END IF
   ! ------
   ! ------
   300 CALL chrblk(CKblin)
   IF (latt) CALL pscatt(CScn(katt + 1), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
   IF (jnchr > 0) CKblin(1:jnchr) = CLine(1:jnchr)
   INchr = jnchr
   IF (INchr > 8) INchr = 8
   IF (INchr == 0 .OR. INchr == -1) THEN
      INchr = 3
      CLine = "^CR"
   ELSE IF (INchr == -3) THEN
      CLine = "#INACT"
      INchr = 6
   ELSE IF (INchr == -4) THEN
      CLine = "#TIMEOUT"
      INchr = 8
      ! ------ CHECK FOR CONTROL CHARACTERS AND SET TO ^nm
   ELSE IF (INchr == 1) THEN
      icc = ichar(CKblin(1:1))
      IF (icc < 32) THEN
         icc = icc * 2 + 1
         CLine = "^" // cnm(icc:icc + 1)
         INchr = 3
      ELSE IF (icc == 127) THEN
         CLine = "^" // cnm(65:66)
         INchr = 3
      END IF
   END IF
   !     SEARCH TRANSLATE TABLE FOR MATCH
   400 is = IB(1, k) + IB(7, k) - IB(13, k) - 1 + 2
   loop30: DO i = 1, IB(14, k)
      is = is + IB(13, k)
      !     CHECK IF FULL RESPONSE OR ABBREVIATIONS ARE ALLOWED
      labbr = .TRUE.
      IF (CScn(is - 1) == ":") labbr = .FALSE.
      IF (CScn(is - 1) == ";") labbr = .FALSE.
      !------ Check if Case sensitive response
      lcasey = .TRUE.
      IF (CScn(is - 1) == ",") lcasey = .FALSE.
      IF (CScn(is - 1) == ";") lcasey = .FALSE.
      ctmp = CLine
      IF (.NOT.lcasey) CALL upcase(ctmp)

      !     FIRST CHECK FOR TABLE ENTRY OF #ANY
      IF (CScn(is) == "#") THEN
         IF (CScn(is + 1) == "A" .AND. CScn(is + 2) == "N" .AND. CScn(is + 3) == "Y") GOTO 450
      END IF
      DO ii = 1, INchr
         IF (CScn(is + ii - 1)/=ctmp(ii:ii)) CYCLE loop30
      END DO
      !     CHECK FOR ABBREVIATION
      IF (.NOT.labbr) THEN
         !     NEXT POSITION MUST BE BLANK TO BE OK
         IF (CScn(is + INchr)/=" ") CYCLE
      END IF
      !     FOUND MATCH

      !     STUFF ONLY ONE LINE IN CLINE, REST IN MACRO BUFFER
      450 CALL chrblk(CLine)
      ! ------
      ! ------ CLEAN UP IF THERE IS AN OLD ERROR MESSAGE THERE
      ! ------
      IF (lmessy) THEN
         IF (latt) CALL pscatt(CScn(katt + 2), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
         IF (lshow) THEN
            CALL vmovcr(imr, imc)
            CALL chrwt(IKb, "                                                 ", nmessy)
         END IF
         IF (latt) THEN
            CALL pscatt(CScn(katt + 1), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
            lmessy = .FALSE.
         END IF
      END IF
      ! ------
      ! ------ ALL CLEANED UP - CONTINUE
      is = is + 9
      DO ii = 1, IB(13, k) - 11
         CLine(ii:ii) = CScn(is + ii - 1)
      END DO
      IF (CScn(is - 11)/="1" .OR. IB(15, k) > 0) THEN
         !     NEED TO USE MACRO BUFFER FOR MULT-LINES
         nl = ichar(CScn(is - 11)) - 48 - 1
         is = is + IB(13, k)
         nlx = nl
         ml = IB(15, k)
         mlx = ml
         !--------------------------------------------------------------------
         !   ** MOVE TO TOP OF BUFFER
         !   ***
         Loop_2_1: DO j = 1, IMacp + 1
            CALL chrblk(clinx)
            CALL pnxtln(k, is, nl, nlx, ml, mlx, clinx, lend)
            IF (lend) GOTO 460
            !   ***
            !   ***
            !   ***
            IF (j == IMacp + 1) EXIT Loop_2_1
            CLbufm(j) = clinx
         END DO Loop_2_1
         WRITE(IDsp, 99002) IMXMCP
         99002 FORMAT(/" ** MACRO BUFFER OVERFLOW -- MAX LINES = ", i5/)
         IMacp = IMXMCP
         LMacro = .FALSE.
         RETURN
         !   ***
         !   ***
         !   ** HIT END OF MACRO, MOVE IT DOWN
         !   ***
         460 IF (j == (IMacp + 1)) THEN
            IMacp = 0
            GOTO 480
         END IF
         DO im = (j - 1), 1, -1
            CLbufm(IMacp) = CLbufm(im)
            IMacp = IMacp - 1
         END DO
         480 LMacro = .TRUE.
         !   ***
      END IF

      IF (lbtest(ib20, 1)) THEN
         CALL verase
         CALL waits(0.1)
         CALL vset("ANSI", "----")
         CALL waits(0.1)
         CALL verase
      ELSE IF (lshow) THEN
         itr = IB(12, k) + ib21
         CALL vmovcr(itr, 1)
      END IF
      IF (lbtest(ib20, 3)) THEN
         CALL waits(0.1)
         CALL vset("TEK", "----")
      END IF

      RETURN
      !   ***
      !     NO MATCH TRY NEXT LINE
   END DO loop30
   nerror = nerror + 1
   !     CHECK FOR TOO MANY ERRORS IN A SEQUENCE
   IF (ib26 > 0) THEN
      IF (nerror > ib26 + 1) THEN
         CLine = "#ABORT"
         Lresp = .TRUE.
         RETURN
      ELSE IF (nerror == ib26 + 1) THEN
         CLine = "#ABORT"
         jnchr = 6
         GOTO 300
      ELSE IF (nerror == ib26) THEN
         CLine = "#SEQERR"
         jnchr = 7
         GOTO 300
      END IF
   END IF
   !     NO MATCH IN ENTIRE TABLE, WRITE MESSAGE AND REQUEST AGAIN
   imr = IB(23, k) + ib21 - 1
   imc = IB(24, k) + ib22 - 1
   IF (latt) CALL pscatt(CScn(katt + 2), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
   IF (.NOT.lshow) THEN
      nmessy = INchr + 27
      CALL chrwt(IKb, ccr // clf // 'Invalid --"' // CLine(1:INchr) // '"-- Re-enter' // ccr // clf&
            , nmessy)
   ELSE
      CALL vmovcr(imr, imc)
      CALL chrwt(IKb, "                                                 ", nmessy)
      CALL vmovcr(imr, imc)
      nmessy = INchr + 23
      CALL chrwt(IKb, 'Invalid --"' // CLine(1:INchr) // '"-- Re-enter', nmessy)
      lmessy = .TRUE.
      CALL vmovcr(ipr, ipc)
      IF (latt) CALL pscatt(cprmta, CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
      CALL chrwt(IKb, "                                     ", jnchr)
   END IF
   IF (latt) CALL pscatt(CScn(katt + 1), CScn, isatt, IB(11, k), IB(29, k), ib30, ipstat)
   GOTO 200
END SUBROUTINE pslscn
