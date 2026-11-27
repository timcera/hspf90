SUBROUTINE chrio1
   IMPLICIT NONE(TYPE, EXTERNAL)
   !*** Start of declarations
   REAL :: Cstr, Cstr4, Cstr5
   INTEGER :: Iact, ibnum, Ibuff, Ilfn, Istat, Istat1, Jlfnx, Klfn, Kstat, Kstat1, mstr1, mstr2, &
         & Nbuff, Nstr, Nstr1, Nstr2, Nstr3, Nstr4, Nstr5, nstrm
   !*** End of declarations

   !     PERFORM CHARACTER IO.
   !     THIS ROUTINE USES HARRIS SPECIFIC CABILITIES AT THIS TIME
   !     IT CAN BE MODIFIED TO BE USED ON OTHER MACHINES IF THE
   !     INTERNALS OF THE MACHINE ARE KNOWN.

   !     FORTRAN WRITES MAY BE USED WHEN CHARACTER I/O IS
   !     IN USE.

   !********************************************************************
   ! NOTE: FORTRAN READ MAY NOT, NOT, BE DONE WHEN IN USE !!!!
   !********************************************************************

   !     PARAMETER (IBLEN=256)

   !     INTEGER*2 IARRAY(9)
   CHARACTER(LEN=*) :: Cstr1, Cstr2, Cstr3
   CHARACTER(LEN=*) :: Ctag, Cact
   CHARACTER(LEN=127) :: cstrm
   !     CHARACTER CBUFF*(IBLEN)
   !     INTEGER              JBUFF(86)
   !     JBUFF(86) X 3 = 258 CHARACTERS.
   LOGICAL :: linit1, l8bit
   !     DATA LINIT1 /.FALSE./
   DATA l8bit/.FALSE./

   !     DATA IBPOS,IBNUM  /0,0/

   ENTRY chrit1(Ilfn, Ibuff, Nbuff)
   !     INTEGER IBUFF(NBUFF)
   !     INITIALIZE CHARACTER CHANNEL #1

   linit1 = .TRUE.
   !     JLFN=ILFN
   !     CALL GIOPLW(JLFN,'51,IBUFF,NBUFF,JSTAT)
   GOTO 200

   ENTRY chrse1(Ctag, Cact, Iact)
   !     CHARACTER*(*) CTAG, CACT
   IF (Ctag == "8BIT") THEN
      IF (Cact == "ON") THEN
         l8bit = .TRUE.
      ELSE
         l8bit = .FALSE.
      END IF
      Iact = 0
   ELSE
      Iact = -1
   END IF
   GOTO 200

   ENTRY chrfn1
   !     FINISH CHARACTER CHANNEL #1

   !     CALL GIOPSW(JLFN,'24,JSTAT)
   linit1 = .FALSE.

   !     FLUSH CHARACTER CHANNEL #1 TYPE AHEAD BUFFER
   !     CALL GIOPSW(JLFN,'54,JSTAT)
   !     CALL STDINC ('N','N','N','Y',J,K)
   ENTRY chrfl1

   !     FLUSH CHARACTER  TYPE AHEAD BUFFER
   !     CALL GIOPSW(JLFNX,'54,JSTAT)
   !     CALL STDINC ('N','N','N','Y',J,K)
   ENTRY chrfl(Jlfnx)

   ENTRY chrbk1(Cstr, Nstr)
   !     CHARACTER*(*) CSTR
   !     BACKSTORE ON CHANNEL #1
   !     CALL CHRHOL(CSTR,1,NSTR,JBUFF,1)
   !     CALL GIOPLW(JLFN,'27,JBUFF,NSTR,JSTAT)
   !     DO 110 I=NSTR,1,-1
   !     CBUFF(IBPOS+1:IBPOS+1) = CSTR(I:I)
   !     IBPOS = MOD(IBPOS+1,IBLEN)
   !     IBNUM = IBNUM+1
   !110  CONTINUE
   GOTO 200

   ENTRY chrst1(Istat1, Kstat1)
   !     PERFORM A STATUS (WAIT UNTIL COMPLETE) OF MOST RECIENT OPERATION
   !     CALL GIOPSW (JLFN,'00,JSTAT)
   !     KSTAT1 = JSTAT
   !     K = JSTAT.AND.'00400000
   !     IF (K.EQ.0) THEN
   Istat1 = 0
   !     ELSE
   !     ISTAT1 = 1
   !     ENDIF
   GOTO 200

   ENTRY chrsi1(Istat, Kstat)
   !     PERFORM A STATUS (WITHOUT WAIT) OF MOST RECIENT OPERATION
   !     CALL GIOPSW (JLFN,'77,JSTAT)
   !     KSTAT = JSTAT
   !     J = JSTAT.AND.'40000000
   !     K = JSTAT.AND.'00400000
   !     IF (J.NE.0) THEN
   !     ISTAT = -1
   !     ELSE
   !     IF (K.EQ.0) THEN
   Istat = 0
   !     ELSE
   !     ISTAT = 1
   !     ENDIF
   !     ENDIF
   GOTO 200

   ENTRY chrwt1(Cstr1, Nstr1)
   !     CHARACTER*(*) CSTR1
   !     WRITE CHARACTERS TO CHANNEL #1
   !     IF (.NOT.LINIT1) GOTO 2000
   !     IF(NSTR1.EQ.0) GO TO 1000
   mstr1 = Nstr1
   IF (Nstr1 < 0) mstr1 = len(Cstr1)
   !     CALL CHRHOL(CSTR1,1,MSTR1,JBUFF,1)
   !     CALL GIOPLW(JLFN,'52,JBUFF,MSTR1,JSTAT)
   !     GO TO 1000
   cstrm = Cstr1
   nstrm = mstr1
   GOTO 100

   ENTRY chrwt(Klfn, Cstr2, Nstr2)
   !     CHARACTER*(*) CSTR2
   !     WRITE CHARACTERS TO UNIT KLFN
   !     IF(NSTR2.EQ.0) GO TO 1000
   mstr2 = Nstr2
   IF (Nstr2 < 0) mstr2 = len(Cstr2)
   !     CALL CHRHOL(CSTR2,1,MSTR2,JBUFF,1)
   !     CALL GIOPLW(KLFN,'52,JBUFF,MSTR2,JSTAT)
   !     GO TO 1000
   cstrm = Cstr2
   nstrm = mstr2
   GOTO 100

   ENTRY chrwi1(Cstr3, Nstr3)
   !     CHARACTER*(*) CSTR3
   !     DO AN IMMEDIATE WRITE WITHOUT WAITING FOR COMPLETION
   !     THIS MUST BE FOLLOWED BY A STATUS CALL BEFORE OTHER I/O

   !     WRITE CHARACTERS TO CHANNEL #1
   !     IF (.NOT.LINIT1) GOTO 2000
   !     IF(NSTR3.LT.1) GO TO 1000
   !     CALL CHRHOL(CSTR3,1,NSTR3,JBUFF,1)
   !     CALL GIOPL (JLFN,'52,JBUFF,NSTR3,JSTAT)
   cstrm = Cstr3
   nstrm = Nstr3
   100 IF (nstrm < 1) THEN
      !     DO 150 I=1,NSTRM
      !     CALL STDOUT ('Y',ICHAR(CSTRM(I:I)))
      !     IARRAY(1) = 512
      !     IARRAY(4) = ICHAR(CSTRM(I:I))
      !     CALL INTRUP (IARRAY,33)
      !150  CONTINUE
      !     WRITE (6, 151) CSTRM(1:NSTRM)
      !151  FORMAT (A,$)
   END IF

   ENTRY chrrd1(Cstr4, Nstr4)
   !     CHARACTER*(*) CSTR4
   !     IF (.NOT.LINIT1) GOTO 2000
   !     READ CHARACTERS FROM CHANNEL #1, WAIT FOR AT LEAST ONE CHARACTER
   !     CALL GIOPSW(JLFN,'51,JSTAT)
   !     NSTR4 = JSTAT .AND. '177777
   !     IF (NSTR4 .GT. LEN (CSTR4)) NSTR4 = LEN(CSTR4)
   !     IF (NSTR4 .GT. 0) THEN
   !     IF ( L8BIT ) THEN
   !     CALL HOLCH8(IBUFF,CSTR4,NSTR4)
   !     ELSE
   !     CALL HOLCH7(IBUFF,CSTR4,NSTR4)
   !     ENDIF
   !     ENDIF
   !     IF (IBNUM.NE.0) THEN
   !     DO 202 I=1,IBNUM
   !     CSTR4(I:I) = CBUFF(MOD(IBPOS+IBLEN,IBLEN):
   !    +   MOD(IBPOS+IBLEN,IBLEN))
   !     IBPOS = MOD(IBPOS-1+IBLEN,IBLEN)
   !     NSTR4 = NSTR4+1
   !202  CONTINUE
   !     IBNUM = 0
   !     CALL STDINC ('N','N','N','N',JCHAR,K)
   !     GOTO 220
   !     ELSE
   !     NSTR4 = 0
   !     ENDIF
   !210  CALL STDINC ('Y','N','Y','N',JCHAR,K)

   !         Wait for at least one character

   !220  IF (JCHAR .GT. 0) THEN

   !         Add character to string

   !        NSTR4 = NSTR4 + 1
   !        CSTR4 (NSTR4:NSTR4) = CHAR(JCHAR)
   !        CALL STDINC ('N','N','N','N',JCHAR,K)
   !        GOTO 220
   !     ENDIF
   GOTO 200

   ENTRY chrri1(Cstr5, Nstr5)
   !     CHARACTER*(*) CSTR5
   !     IF (.NOT.LINIT1) GOTO 2000

   !        Get characters from keyboard, do not wait.
   !           NO-WAIT, ECHO, CHECK, NO-FLUSH

   !     CALL GIOPSW(JLFN,'53,JSTAT)
   !100  NSTR5=JSTAT .AND. '177777
   !     IF(NSTR5 .GT. LEN(CSTR5)) NSTR5=LEN(CSTR5)
   !     IF (NSTR5 .GT. 0) THEN
   !     IF ( L8BIT ) THEN
   !     CALL HOLCH8(IBUFF,CSTR5,NSTR5)
   !     ELSE
   !     CALL HOLCH7(IBUFF,CSTR5,NSTR5)
   !     ENDIF
   !     ENDIF

   !     NSTR5 = 0
   !     IF (IBNUM.NE.0) THEN
   !     DO 302 I=1,IBNUM
   !     CSTR5(I:I) = CBUFF(MOD(IBPOS+IBLEN,IBLEN):
   !    +   MOD(IBPOS+IBLEN-1,IBLEN))
   !     IBPOS = MOD(IBPOS+IBLEN,IBLEN)
   !     NSTR5 = NSTR5+1
   !302  CONTINUE
   ibnum = 0
   !     ELSE
   !     NSTR4 = 0
   !     ENDIF
   !310  CALL STDINC('N','N','N','N',JCHAR,K)

   !320  IF (JCHAR .GT. 0) THEN

   !         Add character to string

   !        NSTR5 = NSTR5 + 1
   !        CSTR (NSTR5:NSTR5) = CHAR(JCHAR)
   !        CALL STDOUT ('Y',JCHAR)
   !        GOTO 310
   !     ENDIF

   200 RETURN

   !     WRITE (3,2010)
   !2010 FORMAT (/' ERROR - CHANNEL #1 NOT INITIALIZED')
   !     CALL HEC_ABORT

END SUBROUTINE chrio1
