SUBROUTINE anread(Iunit, Cpromp, Npromp, Cline, Nline)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Iunit
   CHARACTER(*), INTENT(IN) :: Cpromp
   INTEGER, INTENT(INOUT) :: Npromp
   CHARACTER(*), INTENT(INOUT) :: Cline
   INTEGER, INTENT(INOUT) :: Nline
   !
   ! Local variable declarations
   !
   CHARACTER(64) :: cnam1, cnam2
   INTEGER :: ierr, n, nmax
   LOGICAL, SAVE :: lbatch
   LOGICAL, SAVE :: lfirst
   EXTERNAL chrlnb, getnam
   !
   ! End of declarations
   !

   !     PARAMETER (NBUFF=86)
   !     PERFORM A PROMPTED READ

   !     CHARACTER CHRBUF*80, CJBUFF*132, CLINT*132
   !     CHARACTER*1 CLF,CESC,CCX,CBS*3,CEXCL*2, CDLINE*4, CCS
   !     CHARACTER*1 CCR, CNU
   !     CHARACTER  CONTNT*9, CTYPE*3, CREG*6
   !     CHARACTER CDLIM*1

   !     INTEGER IBUFF(NBUFF), JBUFF(44)
   !     LOGICAL LFDUPX, LCRT, LASYNC, NOWAIT
   !     LOGICAL LMLD, LDLINE

   !     EQUIVALENCE (JBUFF,CJBUFF)

   DATA lfirst/.TRUE./

   !     CNU = CHAR(0)
   WRITE(*, *) "READ FROM UNIT ", Iunit
   !     SEE IF BATCH OR NOT
   IF (lfirst) THEN
      lfirst = .FALSE.
      CALL getnam(5, cnam1, ierr)
      CALL getnam(6, cnam2, ierr)
      IF (cnam1 == cnam2) THEN
         !     IF (CNAM1(1:5).EQ.'stdin') THEN
         lbatch = .FALSE.
      ELSE
         lbatch = .TRUE.
      END IF
   END IF

   nmax = len(Cline)

   !     HERE FOR NON-HARRIS MACHINES
   IF ((Npromp > 0) .AND. (.NOT.lbatch)) THEN
      WRITE(6, 99001) Cpromp(1:Npromp)
      !10   FORMAT (NN,A)
      !10   FORMAT (' ',A\)
      99001 FORMAT(" ", a)
   END IF
   !10   FORMAT (' ',A,$)
   READ(5, 99002, END=100) Cline
   99002 FORMAT(a)

   CALL chrlnb(Cline(1:nmax), Nline)

   IF (lbatch) THEN
      n = Nline
      IF (Nline == 0) n = 1
      IF (Npromp > 0) THEN
         WRITE(6, 99003) Cpromp(1:Npromp), Cline(1:n)
      ELSE
         WRITE(6, 99003) Cline(1:n)
      END IF
   END IF

   RETURN
   100 Nline = -1
   99003 FORMAT(" ", a, a)

   !     IF (LFIRST) THEN
   !     CBS=CHAR(8)//CHAR(32)//CHAR(8)
   !     CCR=CHAR(13)
   !     CESC=CHAR(27)
   !     CLF = CHAR (10)
   !     CEXCL = CHAR (33) // CCR
   !     CCX=CHAR(24)
   !     CCS = CHAR ( 19 )
   !     CDLINE = CHAR(21)
   !     LDLINE = .FALSE.

   !     GET REGISTER INFO
   !     CALL TRMTYP(IUNIT,CTYPE)
   !     IF(CTYPE.EQ.'CRT') THEN
   !     LCRT=.TRUE.
   !     ELSE
   !     LCRT=.FALSE.
   !     ENDIF

   !     IF(CTYPE.EQ.'ASY') THEN
   !     LASYNC=.TRUE.
   !     CALL STTY ( IUNIT, 'SET', 'ICRNL', 'ON', ISTAT)
   !     CDLINE = CNU//CNU//CNU//CNU
   !     CALL STTY ( IUNIT, 'GET', 'DLINE', CDLINE, ISTAT)
   !     LDLINE = .FALSE.
   !     NDLINE = 0
   !     IF ( ICHAR(CDLINE(1:1)) .GT. 0 .AND. ISTAT .EQ. 0 ) THEN
   !     LDLINE = .TRUE.
   !     NDLINE = INDEX ( CDLINE, CNU ) - 1
   !     IF ( NDLINE .LT. 0 ) NDLINE = 4
   !     IF ( NDLINE .EQ. 0 ) LDLINE = .FALSE.
   !     ENDIF
   !     WRITE(3,*)LDLINE,ISTAT,NDLINE,CDLINE
   !     ELSE
   !     LASYNC=.FALSE.
   !     ENDIF

   !     LFDUPX = .TRUE.
   !     CALL GSTRRG('SDX',CONTNT,NC,ISTAT)
   !     IF (ISTAT.EQ.0) THEN
   !     IF(CONTNT(1:3).EQ.'HAL') LFDUPX = .FALSE.
   !     ENDIF

   !     CHECK FOR A 'BATCH' MODE
   !     CALL LFN ( IUNIT, ITYPE)
   !     IF (ITYPE.EQ.-1) THEN
   !     LBATCH = .TRUE.
   !     ELSE
   !     LBATCH = .FALSE.
   !     ENDIF

   !     LFIRST=.FALSE.
   !     ENDIF

   ! --- CHECK TO SEE IF #MLD REGISTER IS SET. IF SET, PLACE THE
   ! --- CHARACTER DELIMETER INTO CDLIM AND SET LOGICAL FLAG LMLD TRUE.

   !     CALL GSTRRG ( 'MLD', CREG, NREG, ISTAT )

   !     IF ( ISTAT .EQ. 0 ) THEN
   !        LMLD = .TRUE.
   !        CDLIM(1:1) = CREG(1:1)
   !        WRITE (*,*) '#MLD REGISTER IS SET: CDLIM ===>', CDLIM(1:1)
   !     ELSE
   !        LMLD = .FALSE.
   !        WRITE (*,*) '#MLD REGISTER IS NOT SET'
   !     ENDIF

   !     Check for global time out

   !     CALL GNUMRG ('STO', IDUM, ILIMIT, ISTAT)
   !     IF ( ISTAT.EQ.0 .AND. ILIMIT.GT.0 ) THEN
   !     CALL DATIME ( IYR, JDAY, ITENTH )
   !     Assume that a timeout will never be more than 10 hours away
   !     If it is must have crossed over midnight!
   !     IF ( ABS( ILIMIT-ITENTH ) .GT. 360000 ) THEN
   !     IF ( ITENTH .LT. ILIMIT ) THEN
   !     ITENTH = ITENTH + 864000
   !     ELSE
   !     ILIMIT = ILIMIT + 864000
   !     ENDIF
   !     ENDIF
   !     Check if past timeout time
   !     IF ( ITENTH .GT. ILIMIT ) THEN
   !     NLINE = -4
   !     RETURN
   !     ENDIF
   !     ENDIF
   !     Check for a register indicating a wait time in seconds
   !     CALL GSTRRG ('SIA', CREG, NREG,  ISTAT)
   !     IF (ISTAT.EQ.0 ) THEN
   !     READ(CREG, 27,IOSTAT=IST) NSECS
   !27   FORMAT(BN,I6)
   !     IF ( NSECS .EQ. 0 .OR. IST .NE. 0 ) THEN
   !     NOWAIT = .TRUE.
   !     ELSE
   !     NOWAIT = .FALSE.
   !     MAXWAT = NSECS * 120
   !     ENDIF
   !     ELSE
   !     NOWAIT = .TRUE.
   !     ENDIF

   !     IF (LBATCH) THEN
   !     READ ( IUNIT, 140, END=110) CLINE
   !     NLINE=NINDXR(CLINE,' ')
   !     RETURN
   !110  NLINE = -1
   !     CLINE = ' '
   !     RETURN
   !     ENDIF

   !     IF (LCRT) THEN
   !     HERE FOR HARRIS CRT INPUT
   !     IF ( NPROMP .GT. 0 ) THEN
   !     WRITE(IUNIT,120)  CPROMP(1:NPROMP)
   !     NP = NPROMP
   !     ELSE
   !     NP = 0
   !     ENDIF
   !120  FORMAT(1X,A,A)
   !     CLINT = ' '
   !     READ ( IUNIT, 140, END=160) CLINE
   !140  FORMAT (A)
   ! 160 NLINE = NINDXR ( CLINE, ' ' )
   !     MLINE = NLINE
   !     IF (NLINE.EQ.0) MLINE = 1
   !     WRITE(3,*)' LINE READ =',CLINE,'=',NP,NLINE
   !     IF(NP.EQ.0) THEN
   !     WRITE(IUNIT, 120)    CLINE(1:MLINE)
   !     ELSE
   !     WRITE(IUNIT, 120)CPROMP(1:NP),CLINE(1:MLINE)
   !     ENDIF
   !     RETURN

   !     ELSE

   !     TURN ON HOT READ FOR THIS LINE
   !     CALL CHRIT1(IUNIT,IBUFF,NBUFF)

   !180  CONTINUE
   !     CLINE(1:NMAX) = ' '
   !     ISSUE PROMPT
   !     NP = NPROMP
   !     LMOV = .TRUE.
   !     LPMT = .TRUE.
   !     IF ( NP .LT. 0 ) LMOV = .FALSE.
   !     IF ( NP .EQ. -99 .OR. NP .EQ. 0 ) LPMT = .FALSE.
   !     IF ( LMOV ) CALL CHRWT1(CCR//CLF,2)
   !     NP = ABS ( NP )
   !     IF ( LPMT ) CALL CHRWT1(CPROMP,NP)

   !     READ IN RESPONSE

   !     J=0
   !200  CONTINUE

   !     IF (NOWAIT) THEN
   !     CALL CHRRD1(CHRBUF,NCHS)
   !     ELSE

   !     Check for a user timing out
   !     INACT = 0
   !     IWAIT = 2
   !     NWAIT = 0

   !205  CONTINUE
   !     Read without waiting for a character
   !     CALL CHRRI1 (CHRBUF, NCHS)
   !     If a character was received, jump out of the loop
   !     IF (NCHS.GT.0) GO TO 210

   !     Have we exceeded the maximum amount of time to wait?
   !     IF (NWAIT.GE.MAXWAT) THEN
   !     NLINE = -3
   !     CALL CHRFN1
   !     RETURN
   !     ENDIF

   !     Wait for the specified amount of time, then bump the counter
   !     CALL WAIT (IWAIT, 0, K)
   !     INACT = INACT + 1
   !     NWAIT = NWAIT + IWAIT
   !     IF (INACT.EQ.4) THEN
   !     IWAIT = 4
   !     ELSE IF (INACT.EQ.30) THEN
   !     IWAIT = 10
   !     ELSE IF (INACT.EQ.80) THEN
   !     IWAIT = 20
   !     ELSE IF (INACT.EQ.160) THEN
   !     IWAIT = 30
   !     ENDIF
   !     GO TO 205
   !     ENDIF

   !210  CONTINUE
   !     DO 220 K=1,NCHS
   !     KZ = K

   !     STRIP ALL BUT 7 BITS WORTH
   !     I=ICHAR(CHRBUF(K:K)) .AND. '177
   !     CHRBUF(K:K)= CHAR(I)

   !     CHECK FOR CONTROL CHAR, BRANCH ON ALPHA-NUMERIC

   !     IF ((CHRBUF(K:K).EQ.CCR).OR.(CHRBUF(K:K).EQ.CLF)) THEN
   !     CHECK FOR CARRIAGE RETURN
   !     IF(LFDUPX) THEN
   !     CALL CHRWT1(CCR,1)
   !     ENDIF
   !     TURN OFF AND RETURN
   !     CALL CHRFN1

   ! --- IF MULTIPLE LINE DELIMETERS ARE USED, CHECK INPUT STRING FOR
   ! --- DELIMETER CHARACTER. IF FOUND, RESET POINTER TO FIRST OCCURRANCE
   ! --- OF DELIMETER AND BACKSTORE REST OF CHARACTER STRING.

   !     IF ( LMLD ) THEN

   !       DO 1002 KK= K, NCHS
   !       IF ( CHRBUF(KK:KK) .EQ. CCR ) CHRBUF(KK:KK) = CDLIM(1:1)
   !       IF ( CHRBUF(KK:KK) .EQ. CLF ) CHRBUF(KK:KK) = CDLIM(1:1)
   !       J = J + 1
   !1002   CLINE(J:J) = CHRBUF(KK:KK)

   !      JP = J - 1
   !      KP = J
   !        DO 1001 I=J,1,-1
   !           IF ( CLINE(I:I) .EQ. CDLIM(1:1) ) THEN
   !              CLINE (I:I) = CCR
   !              JP=I-1
   !              KP=I
   !           ENDIF
   !1001    CONTINUE

   !       IF ( J .NE. KP ) THEN
   !        CHRBUF(1:) = CLINE(KP+1:J)
   !       ENDIF

   !       NCHS = J - KP
   !       J = JP
   !       KZ = 0
   !       CLINE(KP:) = ' '

   !     ENDIF

   !     IF AN ASYNC PORT, AND MORE CHARACTERS THERE, BACKSTORE THEM
   !     IF ((KZ.LT.NCHS).AND.(LASYNC)) THEN
   !     N = NCHS - KZ
   !     CJBUFF(1:N) = CHRBUF(KZ+1:NCHS)
   !     CALL GIOPLW ( 0, '27, JBUFF, N, ISTAT)
   !     ENDIF

   !     NLINE=MIN0(NMAX,J)
   !     IF ( NLINE .LT. 0 ) NLINE = 0
   !     RETURN

   !     ELSE IF(CHRBUF(K:K).EQ.CBS(1:1)) THEN

   !     BACKSPACE
   !     IF BACKSPACE INTO PROMPT, ISSUE ESCAPE
   !     IF (J.LE.0) THEN
   !     CALL CHRWT1(CEXCL,2)
   !     GO TO 180
   !     ENDIF

   !     CALL CHRWT1(CBS,3)

   !     CLINE(J:J) = ' '
   !     J=J-1

   !     ELSEIF ( LDLINE .AND.  (
   !    *                                (CHRBUF(K:K).EQ.CDLINE(1:1)).OR.
   !    *  (CLINE(J:J).EQ.CDLINE(1:1).AND.CHRBUF(K:K).EQ.CDLINE(2:2)).OR.
   !    *(CLINE(J-1:J).EQ.CDLINE(1:2).AND.CHRBUF(K:K).EQ.CDLINE(3:3)).OR.
   !    *(CLINE(J-2:J).EQ.CDLINE(1:3).AND.CHRBUF(K:K).EQ.CDLINE(4:4))))THEN
   !     DELETE LINE SEQUENCE - CHECK IF COMPLETE
   !     IF ( CHRBUF(K:K).EQ.CDLINE(NDLINE:NDLINE) ) THEN
   !     CALL CHRWT1(CEXCL,2)
   !     GO TO 180
   !     ENDIF

   !     J = J + 1
   !     IF (J.GT.NMAX) J=NMAX
   !     CLINE(J:J) = CHRBUF(K:K)

   !     ELSE IF(CHRBUF(K:K).EQ.CCX) THEN
   !     SPECIAL INTERRUPT CONTROL X

   ! ----- If control-S don't echo it, because the terminal will
   ! ----- likely be placed in a hold state !!!!!
   !     ELSE IF ( CHRBUF(K:K) .EQ. CCS ) THEN
   ! ----- do nothing

   !     ELSE
   !     ECHO FOR FULL DUPLEX

   !     IF(LFDUPX) THEN
   !     CALL CHRWT1(CHRBUF(K:K),1)
   !     ENDIF

   !     J = J + 1
   !     IF (J.GT.NMAX) J=NMAX
   !     CLINE(J:J) = CHRBUF(K:K)

   !     ENDIF

   !220  CONTINUE

   !     GO TO 200

   !     ENDIF

END SUBROUTINE anread
