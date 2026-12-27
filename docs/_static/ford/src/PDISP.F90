SUBROUTINE pdisp(Op, Copt, Up)
   USE hec_pint_state, ONLY: ilinep, &
         nf, &
         ibf, &
         ilf
   USE hec_pchar_state, ONLY: cline
   USE hec_pnums_state, ONLY: idsp
   USE hec_pfiles_state, ONLY: ifun
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(*), INTENT(IN) :: Op
   CHARACTER(8), INTENT(INOUT) :: Copt
   LOGICAL, INTENT(IN) :: Up
   !
   ! Local variable declarations
   !
   CHARACTER(17) :: cname, filnam
   INTEGER, SAVE :: col1, col2, ifnd, lpp
   CHARACTER(7) :: colno
   INTEGER :: field, i, istat, j, l, lastln, lfn, line1, line2, nc
   LOGICAL :: found, lframe, newfil
   CHARACTER(4), SAVE :: ifmt
   LOGICAL, EXTERNAL :: lcopts, lisfil
   CHARACTER(133) :: line, string
   CHARACTER(11) :: lineno
   INTEGER, EXTERNAL :: numlin
   EXTERNAL chrlnb, clines, ljstr, pfind, posfl, vatt, verase
   !
   ! End of declarations
   !

   !     Performs DISPLAY, LIST, and FIND commands.

   !     Input parameters -------------------------------------------------
   !        OP - operation 'DISP' or 'FIND'
   !        COPT - options
   !        UP - direction of display or search relative to current
   !              position; TRUE is upward, FALSE is downward.

   !     Options ----------------------------------------------------------
   !        .T - Text only
   !        .F - Frame & text (default)

   !ADD C.PINT
   !ADD C.PCHAR
   !ADD C.PNUMS
   !ADD C.PFILES

   !     Local Variables --------------------------------------------------
   !        FILNAM - default file name
   !        LINE1  - first line
   !        LINE2  - last line
   !        COL1   - first column
   !        COL2   - last column
   !        LPP    - lines per page (screen)
   !        LFN    - unit number of file

   DATA col1, col2/1, 80/
   DATA ifmt/"(I1)"/
   DATA lpp, ifnd/24, 0/

   ! ======================================================================

   !     --- Get parameters from command line
   !     --- Get any options stored in COPT, & set logical for frame

   lframe = .TRUE.
   IF (lcopts(Copt, "T")) lframe = .FALSE.
   IF (lcopts(Copt, "F")) lframe = .TRUE.

   field = 2
   newfil = .FALSE.
   IF ((NF >= 2 .AND. Op == "DISP") .OR. (NF >= 3 .AND. Op == "FIND")) THEN
      cname = CLine(IBf(2):IBf(2) + ILf(2) - 1)
      IF (lisfil(cname)) THEN
         newfil = .TRUE.
         filnam = cname
         line2 = 0
         col1 = 1
         col2 = 80
         field = 3
      ELSE IF (Op == "FIND") THEN
         GOTO 200
      END IF
   END IF

   !     --- Assign file (10 sec max wait)
   !     DELAY = 0

   !     --- Use function file unit since it is available (unused)
   !         at this time.

   lfn = IFun
   IF (lfn == -1) RETURN
   !1000 CALL ASSIGX (LFN, FILNAM, ISTAT)
   OPEN(UNIT = lfn, FILE=filnam, ERR=100, IOSTAT=istat)
   100 IF (istat/=0) THEN
      !        IF (DELAY .LT. 50) THEN
      !           CALL WAITS (.24)
      !           DELAY = DELAY + 1
      !           GO TO 1000
      !        ELSE
      WRITE(*, *) "UNABLE TO ASSIGN FILE, " // filnam
      CLOSE(UNIT = lfn)
      RETURN
      !        ENDIF
   END IF
   !     OPEN (UNIT=LFN)

   IF (newfil) THEN
      CALL clines(lpp)
      lastln = numlin(filnam)
   END IF

   IF (Op == "FIND") line2 = ifnd
   IF (.NOT.Up) THEN
      line1 = min(line2 + 1, lastln)
   ELSE
      line1 = max(line1 - lpp + 4, 1)
   END IF
   line2 = min(line1 + lpp - 5, lastln)

   IF (Op == "FIND") THEN
      !        --- Check for option character on command
      j = ILinep + ILf(1) - 1
      i = index(CLine(ILinep:j), ".") + ILinep - 1
      IF (i > ILinep) THEN
         IF (index(CLine(i:j), "T") > 0) THEN
            !              --- Start at top of file
            line1 = 1
         ELSE IF (index(CLine(i:j), "B") > 0) THEN
            !              --- Start at bottom of file
            line1 = lastln
         END IF
      END IF
      IF (NF >= field) THEN
         string = CLine(IBf(field):IBf(field) + ILf(field) - 1)
         nc = ILf(field)
      END IF
      IF (nc > 0) THEN
         CALL pfind(lfn, string(1:nc), line1, Up, found, IDsp)
      ELSE
         found = .FALSE.
         WRITE(IDsp, "(/A)") " EMPTY STRING"
      END IF

      IF (found) THEN
         ifnd = line1
         line1 = max(line1 - 2, 1)
         line2 = min(line1 + lpp - 5, lastln)
      ELSE
         ifnd = 0
      END IF

   ELSE IF (NF >= field) THEN
      !        --- Get line numbers from command
      cname = CLine(IBf(field):IBf(field) + ILf(field) - 1)
      j = index(cname, "-")
      IF (j > 0) THEN
         nc = j - 1
      ELSE
         nc = ILf(field)
      END IF
      IF (nc > 0) THEN
         !           --- Get start line number from command
         WRITE(ifmt(3:3), "(I1)") nc
         READ(cname(1:nc), ifmt, ERR=200) l
         IF (l > 0) line1 = min(l, lastln)
      END IF

      IF (j > 0) THEN
         !           --- Get end line number from command
         i = j + 1
         j = ILf(field)
         nc = j - i + 1
         IF (nc > 0) THEN
            WRITE(ifmt(3:3), "(I1)") nc
            READ(cname(i:j), ifmt, ERR=200) l
            IF (l > 0) line2 = min(l, lastln)
         END IF
      END IF

      field = field + 1
      IF (NF >= field) THEN
         !           --- Get column numbers from command
         cname = CLine(IBf(field):IBf(field) + ILf(field) - 1)
         j = index(cname, "-")
         IF (j > 0) THEN
            nc = j - 1
         ELSE
            nc = ILf(field)
         END IF
         IF (nc > 0) THEN
            !              --- Get start column number from command
            WRITE(ifmt(3:3), "(I1)") nc
            READ(cname(1:nc), ifmt, ERR=200) l
            IF (l > 0 .AND. l <= 133) col1 = l
         END IF

         IF (j > 0) THEN
            !              --- Get end column number from command
            i = j + 1
            j = ILf(field)
            nc = j - i + 1
            IF (nc > 0) THEN
               WRITE(ifmt(3:3), "(I1)") nc
               READ(cname(i:j), ifmt, ERR=200) l
               IF (l > 0 .AND. l <= 133) col2 = l
            END IF
         END IF

         !           --- Set minimum width of display
         col1 = min(col1, col2 - 1, 132)
         col1 = max(col1, 1)
         col2 = max(col1 + 1, col2)
         col2 = min(col2, 133)
      END IF
   END IF

   IF (found .OR. Op == "DISP") THEN

      IF (line2 > line1 + lpp - 5 .OR. line2 < line1) line2 = min(line1 + lpp - 5, lastln)

      !        --- Position file at line LINE1
      CALL posfl(lfn, line1, istat)
      !        CALL GIOPLW (LFN,'23,IDUM,LINE1-1,ISTAT)

      !        --- Write page header
      WRITE(lineno, "(I5,'-',I5)") line1, line2
      CALL ljstr(lineno, 7, 5, lineno, 7)
      CALL ljstr(lineno, 1, 11, lineno, 1)
      WRITE(colno, "(I3,'-',I3)") col1, col2
      CALL ljstr(colno, 5, 3, colno, 5)
      CALL ljstr(colno, 1, 7, colno, 1)
      CALL verase
      IF (lframe) WRITE(IDsp, 99001) filnam, lineno, colno

      ! ----------------------------------------------------------------------

      99001 FORMAT(/" *** FILE ", a, 5X, "LINES ", a, 5X, "COLUMNS ", a, " ***"/)

      !        --- Display lines LINE1 through LINE2
      DO i = line1, line2
         READ(lfn, "(A)", END=150) line
         CALL chrlnb(line(col1:col2), j)
         j = col1 + j
         IF (found .AND. i == ifnd) CALL vatt(1)
         WRITE(IDsp, "(1X,A)") line(col1:j)
         IF (found .AND. i == ifnd) CALL vatt(0)
      END DO
      IF (line2 < lastln .OR. line2 >= line1 + lpp - 5) GOTO 300

      150 IF (lframe) WRITE(IDsp, "(1X,A)") "<END OF FILE>"
   END IF
   GOTO 300

   200 WRITE(IDsp, "(A)") " INVALID PARAMETER --- " // cname

   300 CLOSE(UNIT = lfn)
END SUBROUTINE pdisp
