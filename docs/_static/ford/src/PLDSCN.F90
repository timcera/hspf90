SUBROUTINE pldscn(Cscrn)
   USE hec_pint_state, ONLY: iscrn
   USE hec_pfiles_state, ONLY: cscnfl, &
         iscn
   USE hec_pnums_state, ONLY: idsp
   USE hec_plflag_state, ONLY: lscn
   USE hec_pscnch_state, ONLY: kib, &
         kscn, &
         kslots, &
         cscn, &
         ib, &
         ic
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Cscrn
   !
   ! Local variable declarations
   !
   CHARACTER(132) :: cline
   CHARACTER(80) :: ctmp
   INTEGER :: i, ia, iba, ie, ii, ilow, is, istat, it, itmp, j, k, katt, n, nl, nreq
   LOGICAL, SAVE :: lfirst
   LOGICAL :: lflush
   EXTERNAL hec_abort, pgfscn, upcase, waits
   !
   ! End of declarations
   !

   !     CHECK SCREEN BUFFER FOR DESIRED SCREEN
   !     IF THERE RETURN, ELSE LOAD DESIRED SCREEN
   !     IF NO ROOM IN BUFFER KICK OUT LOWEST PRIORITY SCREEN

   !ADD C.PINT
   !ADD C.PFILES
   !ADD C.PNUMS
   !ADD C.PLFLAG
   !ADD C.PSCNCH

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

   DATA lfirst/.TRUE./

   IF (IScn == -1) RETURN
   IF (lfirst) THEN
      OPEN(UNIT = IScn, FILE=CScnfl, STATUS="OLD", ERR=300, IOSTAT=istat)
      IC(1) = KSLOTS - 1
      IC(2) = 1
      IC(3) = KSCN
      IC(4) = 1
      lfirst = .FALSE.
   END IF
   !     CHECK IF DESIRED SCREEN IS IN BUFFER
   loop1: DO i = 1, IC(2) - 1
      is = IB(3, i) + IB(1, i) - 1
      ie = is + 7
      it = 0
      DO ii = is, ie
         it = it + 1
         IF (CScn(ii)(1:1)/=Cscrn(it:it)) CYCLE loop1
      END DO
      IScrn = i
      LScn = .TRUE.
      RETURN
   END DO loop1
   REWIND IScn
   DO
      READ(IScn, 99001, END=100) cline
      IF (cline(1:8) == "#SCREEN ") THEN
         IF (cline(9:16) == Cscrn) THEN
            !     FOUND DESIRED SCREEN
            !     MAKE A SLOT FOR IT    - DOES NOT MEAN ROOM AVAILABLE YET !!
            IF (IC(2) > IC(1)) THEN
               IC(2) = IC(2) - 1
               IC(4) = IC(4) - IB(16, IC(2))
            END IF
            j = IC(1) + 1
            ! ------
            !     READ(CLINE,25,ERR=1010)IB(11,J),IB(12,J),IB(21,J),IB(22,J)
            !    + ,IB(19,J),IB(20,J),NL,IB(13,J),IB(26,J),IB(27,J),IB(28,J)
            !  25 FORMAT(16X,4I3,I2,Z2,2I3,I2,I4,I2)
            ! ------
            CALL pgfscn(cline(18:19), "(I2)", IB(11, j))
            IF (IB(11, j) < 0) GOTO 400
            CALL pgfscn(cline(21:22), "(I2)", IB(12, j))
            IF (IB(12, j) < 0) GOTO 400
            CALL pgfscn(cline(24:25), "(I2)", IB(21, j))
            CALL pgfscn(cline(27:28), "(I2)", IB(22, j))
            CALL pgfscn(cline(30:30), "(I1)", IB(19, j))
            CALL pgfscn(cline(32:32), "(Z1)", IB(20, j))
            CALL pgfscn(cline(33:35), "(I3)", nl)
            IF (nl < 0) GOTO 400
            CALL pgfscn(cline(37:38), "(I2)", IB(13, j))
            IF (IB(13, j) < 0) GOTO 400
            CALL pgfscn(cline(40:40), "(I1)", IB(26, j))
            CALL pgfscn(cline(42:44), "(I3)", IB(27, j))
            CALL pgfscn(cline(46:46), "(I1)", IB(28, j))
            CALL pgfscn(cline(48:49), "(I2)", IB(29, j))
            ! ------ Check if screen has ATTRIBUTES
            IF (IB(29, j) > 0) THEN
               ia = 2
            ELSE
               ia = 1
            END IF
            CALL pgfscn(cline(51:52), "(I2)", IB(30, j))

            ! ------
            nreq = IB(11, j) * IB(12, j) * ia + nl * IB(13, j) + 12 + IB(29, j) * IB(11, j)
            IB(16, j) = nreq
            Loop_2_1: DO
               !     CHECK IF THERE IS ROOM IN BUFFER FOR THIS SCREEN
               IF (IC(3) - IC(4) < nreq) THEN
                  !     NEED TO KICK OUT LOWEST PRIORITY SCREEN
                  ilow = IC(2) - 1
                  IF (ilow < 1) GOTO 500
                  IC(2) = IC(2) - 1
                  IC(4) = IC(4) - IB(16, ilow)
                  CYCLE
               END IF
               !     LOAD IN NEW SCREEN, WE KNOW WE HAVE A SLOT AND ENOUGH SPACE
               !     FIND WHICH SLOT AND MOVE THINGS IF NECESSARY
               DO i = 1, IC(2) - 1
                  IF (IB(19, i) > IB(19, j)) EXIT Loop_2_1
                  IF (IB(19, i) == IB(19, j) .AND. IB(16, i) > IB(16, j)) EXIT Loop_2_1
               END DO
               i = IC(2)
               EXIT Loop_2_1
            END DO Loop_2_1
            k = i
            n = k + 1
            IF (k < IC(2)) THEN
               !     MUST MOVE STUFF - BACKWARDS
               DO i = IC(2), n, -1
                  DO ii = 1, KIB
                     IB(ii, i) = IB(ii, i - 1)
                  END DO
               END DO
               !     NOW MOVE CHAR STUFF
               DO ii = IB(2, i), IB(1, i), -1
                  CScn(ii + nreq) = CScn(ii)
               END DO
               IB(1, i) = IB(1, i) + nreq
               IB(2, i) = IB(2, i) + nreq
            END IF

            !     NOW FINISH LOADING NEW STUFF IN SLOT AND CHAR AREA
            DO i = 1, KIB
               IB(i, k) = IB(i, j)
            END DO
            IF (k == IC(2)) THEN
               IB(1, k) = IC(4)
            ELSE
               IB(1, k) = IB(1, n) - nreq
            END IF
            IC(4) = IC(4) + nreq
            IC(2) = IC(2) + 1
            IB(2, k) = IB(1, k) + nreq - 1
            IB(14, k) = 0
            IB(15, k) = 0
            !     READ CHAR IN SCREEN IMAGE
            IB(3, k) = 1
            IB(4, k) = 8
            !------ Keep char position 9,10,11,12 for special ATTRIBUTES
            IB(5, k) = 13
            !     STORE NAME OF SCREEN
            is = IB(1, k) + IB(3, k) - 2
            DO i = 1, 8
               CScn(is + i) = Cscrn(i:i)
            END DO
            ie = IB(1, k) + IB(5, k) - 2
            iba = IB(12, k) * ia
            DO ii = 1, iba + IB(29, k)
               is = ie + 1
               ie = is + IB(11, k) - 1
               READ(IScn, 99002, END=200)(CScn(i), i = is, ie)
               !------
               IF (IB(29, k) > 0 .AND. mod(ii, IB(12, k)) == 0 .AND. ii <= iba) THEN
                  !------ Read one line out of the way ( ie, #ATTRIBUTES or #ATTMAP )
                  READ(IScn, 99001, END=200) cline
                  IF (cline(1:4)/="#ATT") GOTO 600
               END IF
               !------
            END DO
            IB(6, k) = IB(5, k) + IB(11, k) * IB(12, k) * ia + IB(29, k) * IB(11, k) - 1
            !     READ PROMPT LOCATION
            READ(IScn, 99001) cline
            IF (cline(1:8)/="#PROMPT ") GOTO 700
            READ(cline, 99003) IB(17, k), IB(18, k)
            99003 FORMAT(8X, i2, 1X, i2)
            katt = IB(1, k) + IB(4, k)
            CScn(katt) = cline(15:15)
            CScn(katt + 1) = cline(17:17)
            !     READ MESSAGE LOCATION
            READ(IScn, 99001) cline
            IF (cline(1:9)/="#MESSAGE ") GOTO 700
            READ(cline, 99004) IB(23, k), IB(24, k)
            99004 FORMAT(9X, i2, 1X, i2)
            CScn(katt + 2) = cline(16:16)
            !     READ TRANSLATE TABLE
            READ(IScn, 99001) cline
            IF (cline(1:10)/="#TRANSLATE") GOTO 800
            IB(7, k) = IB(6, k) + 1
            READ(cline, 99005) IB(14, k)
            99005 FORMAT(bn, 10X, i4)
            ! ------ Check for flush type-ahead flag
            lflush = .FALSE.
            IF (cline(15:19) == "FLUSH") lflush = .TRUE.
            ! ------
            ie = IB(1, k) + IB(7, k) - 2
            DO ii = 1, IB(14, k)
               READ(IScn, 99001, END=200) ctmp
               !------ Force upper case if case insensitive --- , or ; ----
               IF (ctmp(2:2) == "," .OR. ctmp(2:2) == ";") CALL upcase(ctmp(3:10))
               is = ie + 1
               ie = is + IB(13, k) - 1
               itmp = 0
               DO i = is, ie
                  itmp = itmp + 1
                  CScn(i) = ctmp(itmp:itmp)
               END DO
            END DO
            IB(8, k) = IB(7, k) + IB(14, k) * IB(13, k) - 1
            !     READ APPEND IF PRESENT
            IB(15, k) = 0
            DO
               READ(IScn, 99001) cline
               IF (cline(1:8) == "#APPEND ") THEN
                  IB(9, k) = IB(8, k) + 1
                  READ(cline, 99006) IB(15, k)
                  99006 FORMAT(8X, i2)
                  ie = IB(1, k) + IB(9, k) - 2
                  DO ii = 1, IB(15, k)
                     is = ie + 1
                     ie = is + IB(13, k) - 1
                     READ(IScn, 99002, END=200)(CScn(i), i = is, ie)
                  END DO
                  CYCLE
               ELSE IF (cline(1:10) == "#ENDSCREEN") THEN
                  !     ALL DONE CLEAN UP AND RETURN
                  ! ------ Set Translate count negative to flag a flush of type-ahead
                  IF (lflush) IB(14, k) = -IB(14, k)
                  IScrn = k
                  LScn = .TRUE.
               ELSE
                  GOTO 200
               END IF
               ! ------

               RETURN
            END DO
         END IF
      END IF
   END DO

   ! ------
   100 WRITE(IDsp, 99007) Cscrn
   99007 FORMAT(/, ' Requested screen  "', a, '"  not found')
   CALL waits(2.0)
   LScn = .FALSE.
   RETURN
   200 WRITE(IDsp, 99008) cline
   99008 FORMAT(/, " **** ERROR - UNEXPECTED EOF ON SCREEN FILE"/1X, a/)
   LScn = .FALSE.
   RETURN
   300 WRITE(IDsp, 99009) CScnfl
   99009 FORMAT(/, " **** ERROR - SCREEN FILE NOT FOUND: ", a/)
   LScn = .FALSE.
   RETURN
   400 WRITE(IDsp, 99010) cline
   99010 FORMAT(/, " **** ERROR - ILLEGAL CHAR FOR INTEGER CONVERSION"/1X, a/)
   CALL hec_abort
   500 WRITE(IDsp, 99011) cline
   99011 FORMAT(/, " **** ERROR - BUFFER TOO SMALL FOR SCREEN"/1X, a/)
   CALL hec_abort
   600 WRITE(IDsp, 99012) cline
   99012 FORMAT(/, " **** ERROR - EXPECTED #ATT    - NOT FOUND"/1X, a/)
   CALL hec_abort
   700 WRITE(IDsp, 99013) cline
   99013 FORMAT(/, " **** ERROR - EXPECTED #PROMPT - NOT FOUND"/1X, a/)
   CALL hec_abort
   800 WRITE(IDsp, 99014) cline
   99014 FORMAT(/, " **** ERROR - EXPECTED #TRANSLATE - NOT FOUND"/1X, a/)
   CALL hec_abort
   99001 FORMAT(a)
   99002 FORMAT(80A1)
END SUBROUTINE pldscn
