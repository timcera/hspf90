SUBROUTINE attopn(Iunit, Ckywrd, Cname, Istdin, Istdot, Cstat, Nbit, Caccs, Nlen, Ctype, Cform, &
      & Cmode, Linac, Ldfalt, Istat)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Iunit
   CHARACTER(*) :: Ckywrd
   CHARACTER(*), INTENT(INOUT) :: Cname
   INTEGER, INTENT(IN) :: Istdin
   INTEGER, INTENT(IN) :: Istdot
   CHARACTER(1), INTENT(IN) :: Cstat
   INTEGER, INTENT(IN) :: Nbit
   CHARACTER(1), INTENT(IN) :: Caccs
   INTEGER, INTENT(IN) :: Nlen
   CHARACTER(1), INTENT(IN) :: Ctype
   CHARACTER(1), INTENT(IN) :: Cform
   CHARACTER(1), INTENT(IN) :: Cmode
   LOGICAL, INTENT(IN) :: Linac
   LOGICAL, INTENT(IN) :: Ldfalt
   INTEGER, INTENT(OUT) :: Istat
   !
   ! Local variable declarations
   !
   CHARACTER(11) :: cacc, cfrm
   CHARACTER(3) :: cans
   CHARACTER(7) :: cstt
   INTEGER :: jstat, kln, nname
   LOGICAL :: lapnd, lexist
   CHARACTER(256) :: msg
   INTEGER, EXTERNAL :: nindxr
   EXTERNAL chrlnb, wind
   !
   ! End of declarations
   !

   !-----------------------------------------------------------------------
   !        ROUTINE TO OPEN/ASSIGN FILES TO UNITS
   !-----------------------------------------------------------------------

   nname = len(Cname)

   !        SET PARAMETERS ACCORDING TO CONTROL FIELD

   cacc = "SEQUENTIAL"
   IF (Caccs == "D") cacc = "DIRECT"

   cfrm = "FORMATTED"
   IF (Cform == "U") cfrm = "UNFORMATTED"

   cstt = "UNKNOWN"
   IF (Cstat == "N") cstt = "NEW"
   IF (Cstat == "O") cstt = "OLD"
   IF (Cstat == "S") cstt = "SCRATCH"

   lapnd = .FALSE.
   IF (Cname(1:1) == "+") THEN
      lapnd = .TRUE.
      Cname(1:) = Cname(2:)
      IF (cacc == "DIRECT") THEN
         WRITE(Istdot, 99001) Cname
         99001 FORMAT(" ERROR ** CANNOT APPEND TO A DIRECT ACCESS FILE: ", a)
         STOP
      END IF
   END IF

   !     ITYP = 2
   !     KLN  = INDEX(CNAME,' ') -1
   !     IF (CNAME(1:1) .EQ. ':') ITYP= -1
   !     IF (CNAME(1:1) .EQ. '@') ITYP= -2
   !     IF (CNAME(1:1) .EQ. '*') ITYP= 1

   !     IF (ITYP .NE. 2) THEN
   !       JLN = INDEX(CNAME,' ') -2
   !       IUN = INTGR(CNAME,2,JLN,ISTT)
   !       IF (ISTT .EQ. 0) GO TO 250
   !       IF (ITYP .LE. (-1) ) GO TO 230

   !        FALL THROUGH HERE FOR QUALIFIER SYST

   !     ELSE

   !        MAKE(CREATE) WORK FILES H0-H9 UNBLOCKED FILES

   !       IF (INDEX(CNAME,' ') .NE. 3) GO TO 110
   !       IF (CNAME(1:1) .NE. 'H') GO TO 110
   !       READ (CNAME(2:2),'(I1)',ERR=110) JLN

   !       CALL CDELET (CNAME,IERR)
   !       IF (IERR .NE. 0 .AND. IERR .LT. 21) GO TO 290

   !       CALL CCREAT (CNAME,200,0,-1,IERR)
   !       IF (IERR .NE. 0) GO TO 290

   !       CFRM = 'UNFORMATTED'
   !       GO TO 200
   !     ENDIF

   INQUIRE(FILE=Cname, EXIST=lexist)

   IF (cstt == "NEW") THEN
      CALL chrlnb(Cname, kln)
      Loop_1_1: DO WHILE (.NOT.(lapnd .OR. Ldfalt))
         IF (Cname(1:kln) == "CON") EXIT Loop_1_1
         IF (Linac .AND. lexist) THEN
            DO
               WRITE(Istdot, 99002) Cname(1:kln)
               99002 FORMAT(1X, "[", a, "]", " ALREADY EXISTS...DO YOU WISH TO OVERWRITE IT? ")
               READ(Istdin, "(A)") cans
               IF (index(cans, "Y") == 1) EXIT Loop_1_1
               IF (index(cans, "N") == 1) THEN
                  WRITE(Istdot, 99003)
                  99003 FORMAT(" ENTER NEW FILE NAME: ")
                  READ(Istdin, "(A)") Cname
                  CALL chrlnb(Cname, kln)
                  INQUIRE(FILE=Cname, EXIST=lexist)
                  CYCLE Loop_1_1
               ELSE
                  WRITE(Istdot, '('' UNRECOGNIZED RESPONSE'')')
               END IF
            END DO
         END IF
         GOTO 100
      END DO Loop_1_1
      GOTO 200
   END IF

   100 IF (cstt == "OLD") THEN
      Loop_1_2: DO

         IF (Cname == "CON") lexist = .TRUE.
         IF (lexist .OR. .NOT.Linac) EXIT Loop_1_2

         kln = nindxr(Cname(1:nname), " ")
         WRITE(Istdot, 99004) Cname(1:kln)
         99004 FORMAT(" OPEN STATUS IS OLD BUT FILE [", a, "] DOES NOT EXIST"// &
               &" ENTER ANOTHER FILE NAME: ")
         Cname = " "
         READ(Istdin, "(A)") Cname
         INQUIRE(FILE=Cname, EXIST=lexist)
      END DO Loop_1_2
   END IF

   !-----------------------------------------------------------------------

   !        Apparently Microsoft Fortran V4.00 has difficulty in
   !        handling STATUS = 'UNKNOWN' when 'UNKNOWN' is stored
   !        in a variable name. Same is true with 'SCRATCH'

   !-----------------------------------------------------------------------
   200 IF (cacc == "DIRECT") THEN
      IF (cstt/="SCRATCH") THEN
         OPEN(UNIT = Iunit, FILE=Cname, ACCESS=cacc, FORM=cfrm, RECL=Nlen, STATUS="UNKNOWN", &
               & IOSTAT=jstat, IOMSG=msg)
      ELSE
         OPEN(UNIT = Iunit, ACCESS=cacc, FORM=cfrm, RECL=Nlen, STATUS="SCRATCH", IOSTAT=jstat, &
               & IOMSG=msg)
      END IF

   ELSE IF (cstt/="SCRATCH") THEN
      OPEN(UNIT = Iunit, FILE=Cname, ACCESS=cacc, FORM=cfrm, IOSTAT=jstat, IOMSG=msg)
   ELSE
      OPEN(UNIT = Iunit, ACCESS=cacc, FORM=cfrm, STATUS="SCRATCH", IOSTAT=jstat, IOMSG=msg)
   END IF

   IF (jstat > 0) THEN
      WRITE(Istdot, 99005) jstat, Iunit
      99005 FORMAT(" : ERROR: NUMBER ", i5, " WHILE TRYING TO OPEN UNIT", i4)
      WRITE(Istdot, 99006) msg
      99006 FORMAT(" : ERROR MESSAGE: ", a)
      Istat = jstat
   END IF

   IF (.NOT.lexist .AND. .NOT.Ldfalt) WRITE(Istdot, 99007) Cname
   99007 FORMAT(" : WARNING: FILE GENERATED -- ", a)

   !        WIND FILE TO THE END FOR APPENDING MORE DATA

   IF (lapnd) THEN
      IF (Ldfalt .AND. lexist) WRITE(Istdot, 99008) Cname
      99008 FORMAT(" DATA WILL BE APPENDED TO THE DEFAULT FILE: ", a)
      CALL wind(Iunit)
   END IF

   !200  IF (CMODE .EQ. 'S') CALL ASSIGS (IUNIT,CNAME,IERR)
   !     IF (CMODE .EQ. 'E') CALL ASSIGX (IUNIT,CNAME,IERR)
   !     IF (CMODE .EQ. 'N') CALL CASSIG (IUNIT,CNAME,IERR)

   !     IF (IERR .EQ. 0 .AND. LAPND) THEN
   !       CALL WIND (IUNIT)
   !       IF (LDFALT) WRITE (ISTDOT,210) CNAME
   !210    FORMAT (' DATA WILL BE APPENDED TO THE DEFAULT FILE: ',A)
   !     ENDIF

   !     IF (IERR .EQ. 0) THEN
   !       IF (CACC .EQ. 'DIRECT')
   !    +  OPEN (UNIT=IUNIT,ACCESS=CACC,FORM=CFRM,RECL=NLEN,STATUS=CSTT)
   !       IF (CACC .EQ. 'SEQUENTIAL')
   !    +  OPEN (UNIT=IUNIT,ACCESS=CACC,FORM=CFRM,STATUS=CSTT)
   !       GO TO 999
   !     ENDIF
   !     IF (IERR .NE. 1) GO TO 270

   !        FILE NOT FOUND, SHOULD IT HAVE BEEN?

   !     IF (CSTT .EQ. 'OLD') GO TO 270

   !        FILE TO ASSIGN NOT FOUND, MUST CREATE ONE

   !     IBL = 0

   !       DETERMINE TYPE OF FILE TO CREATE

   !     IF (CACCS .EQ. 'D') THEN
   !       IF (CTYPE .EQ. 'U') IBL=-1
   !       IF (CTYPE .EQ. 'R') IBL=-2
   !     ENDIF

   !-----------------------------------------------------------------------
   !     IGRAN = 0
   !     IF (IBL .LT. 0) IGRAN = 200

   !     LAPND = .FALSE.
   !     CALL CCREAT (CNAME,IGRAN,0,IBL,IERR)
   !     IF (IERR .NE. 0) GO TO 290
   !     CALL CRETYP (CNAME,NBIT,0,IERR)
   !     IF (IERR .NE. 0) GO TO 290

   !     IF (CSTAT .EQ. 'S') GO TO 200
   !     WRITE (ISTDOT,220) CNAME
   !220  FORMAT(' : WARNING: FILE GENERATED -- ',A)
   !     GO TO 200
   !230  WRITE (ISTDOT,240) CNAME
   !240  FORMAT(' UNRECOGNIZED PDN ',A)
   !     GO TO 310

   !250  IF (ITYP .EQ. (-2)) THEN
   !        SPOOL UNIT TO A PDN
   !     CALL SPLPDN (IUNIT,IUN,1,IERR)
   !     IF (IERR .EQ. 0) GO TO 999
   !     GO TO 270
   !     ENDIF

   !-----------------------------------------------------------------------
   !       SITE DEPENDENT CODE..BYPASS ASSIGNMENT TO PDN 2 (HEC'S OPCOM)
   !-----------------------------------------------------------------------

   !     IF (ITYP .NE. (-1) .OR. IUN .NE. 2) GO TO 260
   !     IERR = 6
   !     GO TO 270

   !-----------------------------------------------------------------------
   !260  IF (IUNIT .EQ. IUN .AND. ITYP .EQ. 1) GO TO 999
   !     CALL ASIGNI(IUNIT,IUN,ITYP,IERR)
   !     IF (IERR .EQ. 0) THEN
   !     OPEN (UNIT=IUNIT)
   !     GO TO 999
   !     ENDIF

   !        RESOURCE PDN IF NOT ASSIGNABLE

   !     CALL PTYPE (ITYPE)
   !     IF (ITYPE.EQ.0) THEN
   !     CALL RSCPDN (IUNIT,IUN,1,IERR)
   !     ELSE
   !     CALL RSCPDN (IUNIT,IUN,6,IERR)
   !     ENDIF
   !     CALL RSCPDN (IUNIT,IUN,2,IERR)
   !     IF (IERR .EQ. 0) THEN
   !     OPEN (UNIT=IUNIT)
   !     GO TO 999
   !     ENDIF
   !        WAIT 2 SECONDS AND TAKE STATUS AGAIN
   !     CALL WAITS (2.0)
   !     CALL RSCPDN (IUNIT,IUN,2,IERR)
   !     IF (IERR .EQ. 0) GO TO 999

   !270  WRITE (ISTDOT,280) CKYWRD,CNAME
   !280  FORMAT(' : ERROR:   TRYING TO ASSIGN ',A,' TO ',A)

   !     CALL ASNERR (ISTDOT,IUN,ITYP,IERR)

   !     GO TO 310
   !290  WRITE (ISTDOT,300) CNAME
   !300  FORMAT(' : ERROR:   TRYING TO CREATE ',A)

   !     CALL GENERR (ISTDOT,IERR)

   !310  WRITE (ISTDOT,320)
   !320  FORMAT(' DETECTED IN ROUTINE ATTACH')
   !     STOP

END SUBROUTINE attopn
