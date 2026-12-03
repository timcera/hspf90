!     INTERFACE TO INTEGER*2 FUNCTION SYSTEM [C]

!    * (STRING[REFERENCE])
!     CHARACTER*1 STRING
!     END

SUBROUTINE zcat(Ifltab, Icunit, Icdunt, Inunit, Cinstr, Labrev, Ldosrt, Lcdcat, Norecs)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hec_zdsskz_state, ONLY: knrecs, &
         kmxprt
   USE hec_zdssca_state, ONLY: &
         lextnd, &
         lsort, &
         nopths, &
         jcunit, &
         jnunit, &
         iorder, &
         isunit, &
         maxprt, &
         ibpmax, &
         iepmax, &
         mtotal, &
         ilwflg, &
         int32
   USE hec_zdsscm_state, ONLY: lmap
   USE hec_zdssmz_state, ONLY: munit, &
         mlevel
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(IN), DIMENSION(*) :: Ifltab
   INTEGER, INTENT(IN) :: Icunit
   INTEGER, INTENT(INOUT) :: Icdunt
   INTEGER, INTENT(IN) :: Inunit
   CHARACTER(*), INTENT(IN) :: Cinstr
   LOGICAL, INTENT(INOUT) :: Labrev
   LOGICAL, INTENT(INOUT) :: Ldosrt
   LOGICAL, INTENT(OUT) :: Lcdcat
   INTEGER(KIND=INT32), INTENT(OUT) :: Norecs
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: cdname, cname
   CHARACTER(132) :: cinst
   INTEGER :: i, ipos, j, jpos, m, n, ninst
   INTEGER, DIMENSION(6) :: imxprt, jorder
   LOGICAL :: lerr, lselca
   INTEGER(KIND=INT32) :: numrec
   EXTERNAL chrlnb, gethol, zcaout, zcatfi, zcatit, zerror, zordpn, zsetca
   !
   ! End of declarations
   !

   !     Z - CATALOG,  Generates a listing of record pathnames in a
   !     DSS File.  This subroutine will sort the pathnames on Harris
   !     Computers (takes significantly longer), or Selectively chose
   !     pathnames based on their pathname parts.

   !     Written by Bill Charley at HEC, 1982.

   !     INTEGER*6 IFLTAB(*)
   !     INTEGER IFLTAB(*)
   !     INTEGER*2 SYSTEM

   !     INTEGER IPACK(4), JFTYPE(4)
   !     CHARACTER CSFILE(4)*20

   !ADD C.ZDSSKZ

   !ADD C.ZDSSCA

   !ADD C.ZDSSCC

   !ADD C.ZDSSCM

   !ADD C.ZDSSMZ

   !     IFIELD are the fields to sort with.
   !     (e.g., IFIELD 1 and 2 are the starting and ending
   !     positions of the first part to sort.

   !     DATA CSFILE(1) /'W2'/, IPACK(1) /1/, JFTYPE(1) /0/
   !     DATA CSFILE(2) /'W3'/, IPACK(2) /1/, JFTYPE(2) /0/
   !     DATA CSFILE(3) /'U1'/, IPACK(3) /2/, JFTYPE(3) /-1/
   !     DATA CSFILE(4) /'U2'/, IPACK(4) /3/, JFTYPE(4) /-1/

   cinst = Cinstr
   CALL chrlnb(cinst, ninst)

   IF (MLevel >= 11) THEN
      n = ninst
      IF (n == 0) n = 1
      WRITE(MUnit, 99001) Icunit, Icdunt, Inunit, Labrev, Ldosrt, Lcdcat, ninst, cinst(1:n)
      99001 FORMAT(t6, "-----DSS---Debug:  Enter ZCAT"/, t11, "ICUNIT:", i4, ",  ICDUNT:", i4, &
            ",  INUNIT:", i4, /, t11, "LABREV:", l4, ",  LDOSRT:", l4, ",  LCDCAT:", l4, /, t11, &
            "NINST: ", i4, ",  Instructions: ", a)
   END IF

   !     IF (IFLTAB(1).EQ.4) THEN
   !     CALL ZCATL4 (IFLTAB, ICUNIT, INUNIT, CINSTR, 1, NINST,
   !    *  LABREV, LDOSRT, NORECS)
   !     GO TO 820
   !     ENDIF

   !     Check that IFLTAB is valid (e.g., the DSS file is open)
   IF (Ifltab(1)/=6) CALL zerror(Ifltab, 5, "ZCAT", 0, Ifltab, " ", 0, " ", 0)

   !     Find out how many records are in the file
   numrec = Ifltab(KNrecs)
   !     If no records in the file, error out.
   IF (numrec == 0) THEN
      Norecs = 0

      !     Error Conditions
      !     No Records in the DSS File
      WRITE(MUnit, 99002)
      99002 FORMAT(/" **** ERROR - ZCAT:  No Records in DSS ", &
            "File (Catalog not Created) ****", /)
      GOTO 200
   END IF

   cname = " "
   cdname = " "
   LExtnd = .TRUE.
   LSort = .TRUE.
   IF (Labrev) LExtnd = .FALSE.
   IF (.NOT.Ldosrt) LSort = .FALSE.
   NOpths = 0
   JCunit = Icunit
   JNunit = Inunit
   IF (Inunit/=0) THEN
      REWIND Inunit
      LExtnd = .FALSE.
      LSort = .FALSE.
   END IF
   lselca = .FALSE.

   !     **** NON-HARRIS Sites:  No Sort Flag ****
   LSort = .FALSE.
   !     *****************************************

   !     Determine the length of the sort input file
   IF (LSort) THEN
      MTotal = 0
      DO i = 1, 6
         !     Get the maximum length of each part.  If less than 4, set to 4.
         CALL gethol(Ifltab(KMxprt), i, imxprt(i))
         IF (imxprt(i) < 4) imxprt(i) = 4
         !     Time series records must have a minimum of 6 for the D and E parts
         IF (((i == 4) .OR. (i == 5)) .AND. (imxprt(i) < 6)) imxprt(i) = 6
         MTotal = MTotal + imxprt(i)
      END DO

      !     DOS Sort has a limit of 64,000 bytes.  Is this file too big?
      !     IFSIZ = INT4(MTOTAL+6+2) * NUMREC
      !     IF ((IFSIZ.GE.63950).AND.(NINST.EQ.0)) THEN
      !     WRITE (MUNIT, 400) -2
      !     LSORT = .FALSE.
      !     ENDIF
   END IF

   ISunit(1) = 66
   ISunit(2) = 67
   ISunit(3) = 68
   ISunit(4) = 69

   !     Make an exclusive assignment, so that
   !     no one else can access the catalog while we are writing
   !     to it, and so that we will know that no one is
   !     currently using it.
   !     IF (INUNIT.EQ.0) THEN
   !     CALL GETNAM ( ICUNIT, CNAME, IERR)
   !     IF (IERR.EQ.-1) GO TO 920
   !     IF (IERR.EQ.0) THEN
   !     CLOSE (UNIT=ICUNIT)
   !     CALL CHRLNB (CNAME, ILAST)
   !     OPEN ( UNIT=ICUNIT, FILE=CNAME(1:ILAST), IOSTAT=JERR,
   !    * SHARE='DENYWR')
   !     CALL ASSIGX ( ICUNIT, CNAME, JERR)
   !     IF (JERR.NE.0) GO TO 930
   !     OPEN (UNIT=ICUNIT)
   !     ENDIF
   !     ENDIF

   !     Determine if a condensed version of the catalog is to be produced
   IF (LSort .AND. (Icdunt > 0)) THEN
      Lcdcat = .TRUE.
   ELSE
      Lcdcat = .FALSE.
   END IF

   !     Initialize Variables
   DO i = 1, 6
      jorder(i) = 0
   END DO
   !     Default Order of pathname parts for sorting
   IOrder(1) = 1
   IOrder(2) = 2
   IOrder(3) = 3
   IOrder(4) = 6
   IOrder(5) = 5
   IOrder(6) = 4

   !     Decipher any Instructions passed in:
   !        Is a sort order specified (e.g., O=CB)
   !        Is a Selective Catalog Deisired (e.g., C=FLOW)

   IF (LSort) THEN

      IF (ninst > 0) THEN

         !     Check for a sort order specified
         ipos = index(cinst, "O=")
         IF (ipos/=0) THEN
            !     Yes, a sort order was given.  Deactivate the condensed version
            Lcdcat = .FALSE.
            !     Blank O= for catalog title
            cinst(ipos:ipos + 1) = "   "
            ipos = ipos + 2
            IF (ipos + 2 <= ninst) THEN
               !     Look for 'OFF' as a sort parameter
               IF (cinst(ipos:ipos + 2) == "OFF") THEN
                  cinst(ipos:ipos + 2) = "   "
                  LSort = .FALSE.
                  GOTO 100
               END IF
            END IF

            !     Get the sort order
            Loop_1_1: DO i = 1, 6
               m = index("ABCDEF", cinst(ipos:ipos))
               IF (m == 0) EXIT Loop_1_1
               jpos = i
               jorder(i) = m
               cinst(ipos:ipos) = " "
               ipos = ipos + 1
               IF (ipos > ninst) EXIT Loop_1_1
            END DO Loop_1_1

            !     Fill in any remainding order not specified
            !     First remove from IORDER any parts given by zeroing them out.
            IF (jpos > 0) THEN
               DO i = 1, jpos
                  DO j = 1, 6
                     IF (jorder(i) == IOrder(j)) IOrder(j) = 0
                  END DO
               END DO
            END IF

            !     Now fill in any remaining parts
            jpos = jpos + 1
            IF (jpos <= 6) THEN
               loop180: DO i = jpos, 6
                  Loop_2_2: DO j = 1, 6
                     !     Has this part been specified yet
                     IF (IOrder(j) > 0) THEN
                        !     No - Use it then zero it out.
                        jorder(i) = IOrder(j)
                        IOrder(j) = 0
                        EXIT Loop_2_2
                     END IF
                  END DO Loop_2_2
               END DO loop180
            END IF

            !     COPY BACK COMPLETED ORDER TO IORDER
            DO i = 1, 6
               IOrder(i) = jorder(i)
            END DO

         END IF
      END IF

      !     Attach Work Files needed for sort
      !     DO 240 I=1,4
      !     CALL CCREAT (CSFILE(I), 400, IPACK(I), JFTYPE(I), JERR)
      !     CALL CASSIG (ISUNIT(I), CSFILE(I), IERR)
      !     IF (IERR.NE.0) THEN
      !     WRITE (MUNIT,200) IERR, ISUNIT(I), CSFILE(I)
      99003 FORMAT(" *** ERROR - ZCAT:  Unable to Access Needed Scratch", " Files for Sort ***", /,&
            " The Catalog is NOT Sorted;  Error:", i5, /, " Unit:", i5, "  File: ", a, /)
      !     LSORT = .FALSE.
      !     DO 220 J=1,I
      !     CLOSE (UNIT=ISUNIT(J))
      !220  CONTINUE
      !     ENDIF
      !240  CONTINUE

      !     Open the sort input file.  This file will contain the pathname
      !     parts (in sort order), followed by an integer record number.
      !     That record number corresponds to a catalog line in DSSSORT.TMP
      !     OPEN (UNIT=ISUNIT(1), FILE='DSSSORT.IN', IOSTAT=IERR)
      !     IF (IERR.NE.0) THEN
      !     WRITE (MUNIT, 200) IERR, ISUNIT(1), 'DSSSORT.IN'
      !     LSORT = .FALSE.
      !     ENDIF

      !     This file will contain the catalog lines.  Once the file has been
      !     sorted, the catalog lines will be read from this file to create
      !     the final catalog.
      !     OPEN (UNIT=ISUNIT(3), FILE='DSSSORT.TMP', ACCESS='DIRECT',
      !    * RECL=128, IOSTAT=IERR)
      !     IF (IERR.NE.0) THEN
      !     WRITE (MUNIT, 200) IERR, ISUNIT(3), 'DSSSORT.TMP'
      !     LSORT = .FALSE.
      !     ENDIF

      !     Get the beginning and ending locations of the maximum parts
      !     This is so we can construct a minimum size sort input file
      !     containing the A part followed by the B part, etc.
      IBpmax(1) = 1
      j = IOrder(1)
      IEpmax(1) = imxprt(j)
      DO i = 2, 6
         IBpmax(i) = IEpmax(i - 1) + 1
         j = IOrder(i)
         IEpmax(i) = IBpmax(i) + imxprt(j) - 1
      END DO

   END IF

   !     Look for Selective Catalog Parameters
   100 IF (ninst > 0) THEN
      CALL zsetca(cinst, lselca)
      IF (ILwflg == -1) THEN

         !     Catalog File Not Attached
         !920  CONTINUE
         !     WRITE (MUNIT,921)
         !921  FORMAT (/' **** ERROR - ZCAT:  Catalog File Not ',
         !    * 'Attached (New Catalog Not Created)',/)
         !     GO TO 800

         !     Error during Exclusive Assign
         !930  CONTINUE
         !     WRITE (MUNIT,931)
         !931  FORMAT (/' **** ERROR - ZCAT:  Catalog file Currently in use;',
         !    * /,' Cannot Create New Catalog at this Time.',/)
         !     GO TO 800

         !     Could not reopen the catalog file
         !940  CONTINUE
         !     WRITE (MUNIT,941) CNAME
         !941  FORMAT (/' **** ERROR - ZCAT:  Cannot Re-open Catalog File',/
         !    * ' Catalog File: ',A,/)
         !     GO TO 820

         !     Could not reopen the catalog file
         !950  CONTINUE
         !     WRITE (MUNIT,951) CDNAME
         !951  FORMAT (/' ****CAUTION - ZCAT:  Cannot Re-open Condensed Catalog',
         !    * /,' Condensed Catalog File: ',A,/)
         !     GO TO 820

         !     Error in selective parameter
         WRITE(MUnit, 99004)
         99004 FORMAT(" **** ERROR - ZCAT:  Invalid Selective Catalog", " Parameter ***")
         GOTO 200
      END IF
   END IF

   IF (.NOT.LSort) Lcdcat = .FALSE.

   IF (Lcdcat) THEN
      !     Initialize MAXPRT
      DO i = 1, 6
         MAxprt(i) = 6
      END DO
      MAxprt(7) = 3
      !     CALL GETNAM ( ICDUNT, CDNAME, IERR)
      !     IF (IERR.EQ.-1) GO TO 920
      !     IF (IERR.EQ.0) THEN
      !     CLOSE (UNIT=ICDUNT)
      !     CALL CHRLNB (CDNAME, ILAST)
      !     OPEN ( UNIT=ICDUNT, FILE=CDNAME(1:ILAST), IOSTAT=JERR,
      !    * SHARE='DENYWR')
      !     CALL ASSIGX ( ICDUNT, CDNAME, JERR)
      !     IF (JERR.NE.0) GO TO 930
      !     OPEN (UNIT=ICDUNT)
      !     ENDIF
   END IF

   !     Write the title to the catalog
   CALL zcatit(Ifltab, Icunit, lselca, .FALSE., cinst, lerr)
   IF (lerr) THEN

      !     Error During Write
      WRITE(MUnit, 99005)
      99005 FORMAT(/" **** ERROR - ZCAT:  Error During Write to", " the Catalog File ***", /, &
            " Unable to Complete Catalog", /)
   ELSE

      IF (Inunit == 0) THEN
         !     Now obtain a list of the pathnames from the DSS File
         CALL zcatfi(Ifltab, LExtnd, lselca, Lcdcat, .FALSE., lerr)
      ELSE
         !     Obtain a list of pathnames from the current catalog file
         CALL zordpn(lselca, lerr)
      END IF
      IF (.NOT.(lerr)) THEN

         Norecs = NOpths

         !     Sorting Software interface
         !     This sort uses the Harris Computer Utility sort software
         IF (LSort) THEN

            IF (MLevel > 2) WRITE(MUnit, *) "Sorting..."

            !     ENDFILE ISUNIT(1)
            !     REWIND ISUNIT(1)
            !     CLOSE (UNIT=ISUNIT(1))

            !     Is the input file to large to sort?)
            !     CALL FILEN ('DSSSORT.IN'//CHAR(0), 0, 'F', CSCRAT,
            !    * IFSIZ, CSCRAT, CSCRAT, IDUM, ISTAT)
            !     IF (IFSIZ.GT.63950) THEN
            !     IERR = -1
            !     GO TO 340
            !     ENDIF

            !     I = SYSTEM ('SORT <DSSSORT.IN >DSSSORT.OUT'C)
            !     CALL system ('sort <DSSSORT.IN >DSSSORT.OUT'//CHAR(0))
            !     Check to see if the sort occurred (was there an error?)
            !     CALL FILEN ('DSSSORT.OUT'//CHAR(0), 0, 'F', CSCRAT,
            !    * IFSIZ, CSCRAT, CSCRAT, IDUM, ISTAT)

            !     IF ((IFSIZ.GT.50).AND.(ISTAT.EQ.0)) THEN
            !     OPEN (UNIT=ISUNIT(2), FILE='DSSSORT.OUT', STATUS='OLD',
            !    * IOSTAT=IERR)
            !     ELSE
            !     IERR = -1
            !     ENDIF

            !     IF (IERR.NE.0) THEN
            !     WRITE (MUNIT, 400) IERR
            !400  FORMAT (' ZCAT:  Insufficient Space Available for Sort:',I6,/)
            !     LCDCAT = .FALSE.
            !     OPEN (UNIT=ISUNIT(2), FILE='DSSSORT.IN', STATUS='OLD',
            !    * IOSTAT=IERR)
            !     IF (IERR.NE.0) GO TO 910
            !     Rewrite the title to the catalog
            !     REWIND (ICUNIT)
            !     LSORT = .FALSE.
            !     CALL ZCATIT (IFLTAB, ICUNIT, LSELCA, .FALSE., CINST, LERR)
            !     LSORT = .TRUE.
            !     IF (LERR) GO TO 910
            !     ELSE
            !     OPEN (UNIT=ISUNIT(1), FILE='DSSSORT.IN', IOSTAT=IERR)
            !     ENDIF

            !     Call the sort initializer
            !     CALL MSINIT(4HSORT)

            !     Indicate the reocrd length
            !     CALL MSREC(MTOTAL+128)

            !     Identify scratch Files Available (already assigned)
            !     CALL MSFILE(2HIN,ISUNIT(1))
            !     CALL MSFILE(3HOUT,ISUNIT(2))
            !     CALL MSFILE(4HWORK,ISUNIT(3))
            !     CALL MSFILE(4HWORK,ISUNIT(4))

            !     The sort is based on ASCII characters
            !     CALL MSMODE(8HSYMBOLIC)

            !     Define the sort sequence
            !     CALL MSFLD (1, MTOTAL, 9HASCENDING)

            !     Now do the sort
            !     CALL MS

            !     Transform the sorted output file into a catalog

            !     ENDFILE ISUNIT(2)
            !     REWIND ISUNIT(2)

            IF (Lcdcat) CALL zcatit(Ifltab, Icdunt, lselca, .TRUE., cinst, lerr)

            !     DONE!
            CALL zcaout(Ifltab, Icunit, Icdunt, Lcdcat, Norecs)
         END IF
      END IF
   END IF

   !     Reached the end of file without getting all the pathnames
   !     IF ((LSORT).AND.(MLEVEL.GE.1)) WRITE (MUNIT, 720)
   !720  FORMAT (' WARNING:  Incomplete Catalog (Insufficient Disk'
   !    * ' Space to Complete Sorted Catalog)')

   !     IF (LDOSRT) CLOSE (UNIT=ISUNIT(1), STATUS='DELETE')
   !     IF (LDOSRT) CLOSE (UNIT=ISUNIT(2), STATUS='DELETE')
   !     IF (LDOSRT) CLOSE (UNIT=ISUNIT(3), STATUS='DELETE')
   !     IF (LDOSRT) THEN
   !     DO 760 I=1,4
   !     CLOSE (UNIT=ISUNIT(I))
   !760  CONTINUE
   !     ENDIF

   !     Re-attach the Catalog File with a Normal Assignment
   !     ENDFILE (UNIT=ICUNIT)
   !     IF (INUNIT.EQ.0) THEN
   !     CLOSE (UNIT=ICUNIT)
   !     OPEN (UNIT=ICUNIT,FILE=CNAME,IOSTAT=IERR)
   !     CALL CHRLNB (CNAME, ILAST)
   !     OPEN ( UNIT=ICUNIT, FILE=CNAME(1:ILAST), IOSTAT=IERR,
   !    * SHARE='DENYNONE')
   !     IF (IERR.NE.0) GO TO 940
   !     ENDIF

   !     IF ((CDNAME(1:2).NE.'  ').AND.(ICDUNT.GT.0)) THEN
   !     CLOSE (UNIT=ICDUNT)
   !     OPEN (UNIT=ICDUNT,FILE=CDNAME,IOSTAT=IERR)
   !     CALL CHRLNB (CDNAME, ILAST)
   !     OPEN ( UNIT=ICDUNT, FILE=CDNAME(1:ILAST), IOSTAT=IERR,
   !    * SHARE='DENYNONE')
   !     IF (IERR.NE.0) GO TO 950
   !     ENDIF

   200 LMap = .FALSE.
   IF (MLevel >= 11) WRITE(MUnit, 99006)
   99006 FORMAT(t6, "-----DSS---Debug:  Exit ZCAT")
   RETURN

END SUBROUTINE zcat
