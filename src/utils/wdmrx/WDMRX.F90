!!proprietary or closed source code
!
PROGRAM wdmrx
   IMPLICIT NONE
   !
   ! Local variable declarations
   !
   INTEGER :: option
   EXTERNAL basic, patch1
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     strong medicine for an ailing wdm file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +
   Loop_1_1: DO

      !     + + + END SPECIFICATIONS + + +

      !       Option: 0-done,1-general,2-patch1
      WRITE(*, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(" Select a processing option:", /, "   0 - done", /, &
            &"   1 - general: check of pointers", /, &
            "   2 - patch 1: required if n-day option ", &
            &"in swstat version 3.2 was used.")
      READ(*, *) option
      IF (option == 1) THEN
         !         basic check of pointers and version of wdm file
         CALL basic
      ELSE IF (option == 2) THEN
         !         patch to fix attribute conflict for 443 & 444 problem
         !         introduced when Aqua Terra added character attributes
         !         datcre and datmod for GenScn and USGS added integer
         !         attributes seadbg and seadnd for swstat, both using
         !         the same index numbers.  Fix involves checking for the
         !         use of the attributes and changing seadbg and seadnd
         !         to 446 and 447 if they are found.  When the fix has
         !         been made, the directory record has position 112 set
         !         to a non-zero number.  This patch should be run on
         !         wdm files that contain data sets analyzed using the
         !         n-day option in swstat version 3.2.
         CALL patch1
      ELSE
         !         assume done, force it
         option = 0
         WRITE(*, 99002)
         99002 FORMAT(//, " Done processing", //)
      END IF
      IF (option == 0) EXIT Loop_1_1
   END DO Loop_1_1

END PROGRAM wdmrx


!!proprietary or closed source code

SUBROUTINE basic
   IMPLICIT NONE
   ! PARAMETER definitions
   INTEGER, PARAMETER :: PCHNLN = 24000

   !  + + + PURPOSE + + +
   !     Basic check of pointers and version of a wdm file.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(10), DIMENSION(4), SAVE :: clev
   CHARACTER(3), DIMENSION(2), SAVE :: copt
   CHARACTER(10), DIMENSION(9), SAVE :: dtype

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: addfre, cdsn, chflg, clen, cnow, crec, dnow, dof, donfre, dpos, dpt, drc, ecnt, &
         & frerec, i, j, k, l, lstfre, m, maxrec, miscnt, outlev, pdat, pdatv, pdp, poff, prec, &
         & psa, psastr, pup, recid, recrdl, revfg, sacnt, updflg, wdmfl, wdmsfl, wrtflg
   CHARACTER(1) :: ans
   CHARACTER(6) :: atname
   INTEGER, ALLOCATABLE, DIMENSION(:) :: cbuf
   INTEGER, DIMENSION(512) :: dbuf, ibuf, ubuf
   INTEGER, DIMENSION(8) :: dchn
   INTEGER, DIMENSION(9) :: dcnt, ldcnt
   INTEGER, DIMENSION(400) :: doff, drec
   CHARACTER(64) :: fname, versn
   REAL, DIMENSION(512) :: rbuf
   INTEGER, ALLOCATABLE, DIMENSION(:) :: userec

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuf, rbuf)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dtype/"TIMESERIES", "TABLE", "SCHEMATIC", "PROJECT", "VECTOR", "RASTER", "SPACE-TIME", &
         &"ATTRIBUTE", "MESSAGE"/
   DATA clev/"FILE", "DATASET", "GROUP", "BLOCK"/
   DATA copt/"NO", "YES"/

   !  + + + EXTERNALS + + +
   EXTERNAL chain, chkatr, chkdir, chkmes, chkspt, chktab, chktim, chkvec, wdptsp

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

   !     version info for what on unix

   ALLOCATE(cbuf(PCHNLN), userec(384000))

   wdmfl = 12
   WRITE(*, *) "NAME OF YOUR WDM FILE? "
   READ(*, 99001) fname

   !     + + + FORMATS + + +
   99001 FORMAT(a64)
   !     record length: 2048-unix, 512-vax, 1024-prime, 2048-pc
   !     Let us find out what it is for this system/compiler...
   !       first time called, determine compiler flag specific
   !       definition of RECL units in OPEN

   !       create a small file and try to write different size strings
   wdmsfl = 14
   OPEN(UNIT = wdmsfl, STATUS="SCRATCH", ACCESS="DIRECT", FORM="UNFORMATTED", RECL=4)
   WRITE(wdmsfl, REC=1, ERR=100) "1234567890123456"
   recrdl = 512
   GOTO 300
   100 WRITE(wdmsfl, REC=1, ERR=200) "12345678"
   recrdl = 1024
   GOTO 300
   200 WRITE(wdmsfl, REC=1, ERR=300) "1234"
   recrdl = 2048
   300 CLOSE(wdmsfl, STATUS="DELETE")

   OPEN(UNIT = wdmfl, FILE=fname, ACCESS="DIRECT", STATUS="OLD", RECL=recrdl, FORM= &
         "UNFORMATTED", &
         & ERR=500)

   OPEN(UNIT = 10, FILE="DUMP.OUT")

   WRITE(*, *) "OUTPUT LEVEL(0-WDM,1-DSN,2-GRP,3-BLK)? "
   READ(*, *) outlev
   WRITE(10, 99004) clev(outlev + 1)
   99004 FORMAT(" OUTPUT LEVEL IS ", a10)
   WRITE(*, *) "UPDATE FLAG(0-NO,1-YES)? "
   READ(*, *) updflg
   WRITE(10, 99006) copt(updflg + 1)
   99006 FORMAT(" UPDATE OPTION IS ", a3/)

   READ(wdmfl, REC=1) ibuf
   maxrec = ibuf(29)
   frerec = ibuf(31)
   WRITE(10, 99003) fname, maxrec, frerec
   WRITE(*, 99003) fname, maxrec, frerec
   !     attribute fixed flag
   WRITE(10, 99007) ibuf(112)
   WRITE(*, 99007) ibuf(112)
   !     dsn counts
   DO i = 1, 9
      ldcnt(i) = ibuf(30 + i * 2)
      dcnt(i) = 0
   END DO
   WRITE(10, 99005)(ldcnt(i), i = 1, 9)
   WRITE(*, 99005)(ldcnt(i), i = 1, 9)

   !     chains of like datasets
   ecnt = 0
   DO i = 1, 9
      !       each dataset type
      IF (ldcnt(i) > 0) THEN
         !         some exist
         dnow = 1
         cnow = 1
         cdsn = ibuf(31 + i * 2)
         dchn(cnow) = cdsn
         !           decide where the next dsn in chain starts
         320 dpt = 113 + (cdsn - 1) / 500
         drc = ibuf(dpt)
         READ(wdmfl, REC=drc, ERR=340) dbuf
         dof = mod(cdsn - 1, 500) + 5
         crec = dbuf(dof)
         IF (crec == 0) THEN
            !             dataset in chain not found
            WRITE(*, 99011) cdsn
            WRITE(10, 99011) cdsn
            dnow = ldcnt(i)
         ELSE IF (ldcnt(i) > 1) THEN
            !             find next dataset
            dnow = dnow + 1
            cnow = cnow + 1
            READ(wdmfl, REC=crec, ERR=340) dbuf
            dchn(cnow) = dbuf(2)
            cdsn = dchn(cnow)
         END IF
         GOTO 360
         !             read error on wdmfl
         340 WRITE(*, 99011) cdsn
         WRITE(10, 99011) cdsn
         ecnt = ecnt + 1
         !               some kind of big problem
         IF (ecnt > 10) STOP
         360 IF (cnow == 8 .OR. dnow == ldcnt(i)) THEN
            !             time to write part of chain
            IF (dnow <= 8) THEN
               !               include dataset type header
               WRITE(*, 99009) dtype(i), (dchn(j), j = 1, cnow)
               WRITE(10, 99009) dtype(i), (dchn(j), j = 1, cnow)
            ELSE
               !               just part of chain
               WRITE(*, 99010)(dchn(j), j = 1, cnow)
               WRITE(10, 99010)(dchn(j), j = 1, cnow)
            END IF
            cnow = 0
         END IF
         !           more in this chain?
         IF (dnow < ldcnt(i)) GOTO 320
      END IF
   END DO
   !     assume records not used
   DO i = 1, maxrec
      userec(i) = 0
   END DO
   !     first record is master directory
   userec(1) = -3
   !     look for more directories
   dpos = 0
   WRITE(*, 99008)
   WRITE(10, 99008)
   DO i = 113, 512
      IF (ibuf(i)/=0) THEN
         !         directory record
         dpos = dpos + 1
         drec(dpos) = ibuf(i)
         doff(dpos) = (i - 113) * 500
         WRITE(*, 99012) dpos, drec(dpos), doff(dpos) + 1, doff(dpos) + 500
         WRITE(10, 99012) dpos, drec(dpos), doff(dpos) + 1, doff(dpos) + 500
         !         check directory details
         READ(wdmfl, REC=drec(dpos), ERR=380) dbuf
         GOTO 400
         !           very bad news, read error on directory record
         380 WRITE(*, 99019) drec(dpos), dpos
         WRITE(10, 99019) drec(dpos), dpos
         400 CALL chkdir(maxrec, doff(dpos), dbuf)
         userec(drec(dpos)) = -1
      END IF
   END DO
   WRITE(*, 99013)
   WRITE(10, 99013)
   !     free records
   IF (frerec > 0) THEN
      chflg = 1
      recid = -2
      CALL chain(wdmfl, frerec, chflg, maxrec, recid, updflg, PCHNLN, userec, cbuf, i)
      WRITE(*, 99014)(cbuf(j), j = 1, i)
      WRITE(10, 99014)(cbuf(j), j = 1, i)
      !       save record number of last free record
      lstfre = cbuf(i)
   ELSE
      !       no free records
      WRITE(*, 99015)
      WRITE(10, 99015)
   END IF

   !     datasets
   chflg = 2
   DO i = 1, dpos
      !       loop for each directory
      READ(wdmfl, REC=drec(i), ERR=450) dbuf
      DO j = 5, 504
         !         loop for each possible dataset
         IF (dbuf(j) > 0) THEN
            !           process a dataset
            cdsn = doff(i) + j - 4
            READ(wdmfl, REC=dbuf(j), ERR=420) ibuf
            revfg = 0
            IF (cdsn/=ibuf(5)) THEN
               !             problem, may not be label
               WRITE(*, 99017) cdsn, ibuf(5)
               WRITE(10, 99017) cdsn, ibuf(5)
            ELSE
               !             do details of dsn
               wrtflg = 0
               Loop_3_1: DO
                  revfg = 0
                  CALL chain(wdmfl, dbuf(j), chflg, maxrec, cdsn, updflg, PCHNLN, userec, cbuf, &
                        & clen)
                  IF (outlev >= 1) THEN
                     IF (wrtflg == 0) THEN
                        !                   header for dataset
                        WRITE(*, 99016) cdsn, ibuf(6), dtype(ibuf(6)), clen
                        WRITE(10, 99016) cdsn, ibuf(6), dtype(ibuf(6)), clen
                        wrtflg = 1
                     END IF
                     !                 chain for dataset
                     WRITE(10, 99020)(cbuf(k), k = 1, clen)
                     99020 FORMAT("             CHAIN: ", 12I8, /, (16X, 12I8))
                  END IF
                  !               check the datasets pointers
                  WRITE(10, 99021)(ibuf(k), k = 8, 12)
                  99021 FORMAT("      GEN POINTERS: ", 5I8)
                  pdp = ibuf(8)
                  pup = ibuf(9)
                  psa = ibuf(10)
                  IF (psa > 0) THEN
                     !                 search attributes available
                     sacnt = ibuf(psa)
                     psastr = ibuf(psa + 1)
                  ELSE
                     !                 no search attributes available
                     sacnt = 0
                     psastr = 0
                  END IF
                  pdat = ibuf(11)
                  pdatv = ibuf(12)
                  IF (pdp > 0) THEN
                     !                 to pointers
                     WRITE(10, 99022)(ibuf(pdp))
                     99022 FORMAT("       TO POINTERS: ", i8)
                  END IF
                  IF (pup > 0) THEN
                     !                 from pointers
                     WRITE(10, 99023)(ibuf(pup))
                     99023 FORMAT("     FROM POINTERS: ", i8)
                  END IF
                  WRITE(10, 99024) sacnt, psastr
                  99024 FORMAT("     SATTR CNT,PTR: ", 2I8)
                  IF (psa > 0) THEN
                     !                 search attributes
                     IF (sacnt > 0) THEN
                        DO k = 1, sacnt
                           !                     details of each attribute
                           l = psa + (2 * k)
                           WRITE(10, 99025) k, ibuf(l), ibuf(l + 1)
                           99025 FORMAT("     ATTRIB NUM,IND,LOC: ", 3I8)
                           IF (ibuf(l) == 1) THEN
                              atname = "TSTYPE"
                              m = ibuf(l + 1)
                              WRITE(10, 99026) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 2) THEN
                              atname = " STAID"
                              m = ibuf(l + 1)
                              WRITE(10, 99026) atname, (ibuf(l), l = m, m + 3)
                           ELSE IF (ibuf(l) == 17) THEN
                              atname = " TCODE"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 27) THEN
                              atname = " TSBYR"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 32) THEN
                              atname = "TSFILL"
                              m = ibuf(l + 1)
                              WRITE(10, 99028) atname, rbuf(m)
                              99028 FORMAT("                   NAME: ", 4X, a6, /, &
                                    &"                  VALUE: ", f10.2)
                           ELSE IF (ibuf(l) == 33) THEN
                              atname = "TSSTEP"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 34) THEN
                              atname = "TGROUP"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 40) THEN
                              atname = "AGENCY"
                              m = ibuf(l + 1)
                              WRITE(10, 99026) atname, (ibuf(l), l = m, m + 1)
                           ELSE IF (ibuf(l) == 45) THEN
                              atname = "STANAM"
                              m = ibuf(l + 1)
                              WRITE(10, 99026) atname, (ibuf(l), l = m, m + 11)
                           ELSE IF (ibuf(l) == 51) THEN
                              atname = "ISTAID"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 83) THEN
                              atname = "COMPFG"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 84) THEN
                              atname = "TSFORM"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           ELSE IF (ibuf(l) == 85) THEN
                              atname = "VBTIME"
                              m = ibuf(l + 1)
                              WRITE(10, 99027) atname, ibuf(m)
                           END IF
                        END DO
                     END IF
                  END IF
                  !               check free space pointer
                  CALL wdptsp(ibuf(pdat + 1), prec, poff)
                  IF (outlev >= 1) THEN
                     WRITE(10, 99041) prec, poff
                     99041 FORMAT("     FREE POS OF DATA:", 2I8)
                  END IF
                  IF (prec/=cbuf(clen)) THEN
                     !                 bad free space pointer
                     IF (outlev == 0) THEN
                        !                   need to know what dsn
                        WRITE(*, 99016) cdsn, ibuf(6), dtype(ibuf(6))
                        WRITE(10, 99016) cdsn, ibuf(6), dtype(ibuf(6))
                     END IF
                     WRITE(*, 99030) prec
                     WRITE(10, 99030) prec
                     IF (updflg == 1) THEN
                        !                   update the forward pointer in the right last record
                        READ(wdmfl, REC=prec) ubuf
                        ubuf(4) = 0
                        WRITE(wdmfl, REC=prec) ubuf
                        revfg = 1
                     END IF
                  END IF
                  IF (ibuf(6) == 1) THEN
                     !                 timeseries dataset, check timeseries groups
                     dcnt(1) = dcnt(1) + 1
                     IF (outlev >= 2) THEN
                        WRITE(10, 99031)
                        99031 FORMAT("         CHECKING TIMSERIES GROUPS")
                     END IF
                     CALL chktim(wdmfl, clen, cbuf, pdat, pdatv, cdsn, outlev, prec, poff, ibuf, &
                           & revfg)
                  ELSE IF (ibuf(6) == 2) THEN
                     !                 table dataset
                     dcnt(2) = dcnt(2) + 1
                     IF (outlev >= 2) THEN
                        WRITE(10, 99032)
                        99032 FORMAT("         CHECKING TABLE GROUPS")
                     END IF
                     CALL chktab(wdmfl, clen, cbuf, pdat, pdatv, outlev, ibuf, revfg)
                  ELSE IF (ibuf(6) == 3) THEN
                     !                 schematic dataset
                     dcnt(3) = dcnt(3) + 1
                  ELSE IF (ibuf(6) == 4) THEN
                     !                 project dataset
                     dcnt(4) = dcnt(4) + 1
                  ELSE IF (ibuf(6) == 5) THEN
                     !                 vector dataset, check cluster
                     dcnt(5) = dcnt(5) + 1
                     IF (outlev >= 2) THEN
                        WRITE(10, 99033)
                        99033 FORMAT("         CHECKING VECTOR GROUPS")
                     END IF
                     CALL chkvec(wdmfl, clen, cbuf, pdat, pdatv, cdsn, outlev, prec, poff, ibuf, &
                           & revfg)
                  ELSE IF (ibuf(6) == 6) THEN
                     !                 rastor dataset
                     dcnt(6) = dcnt(6) + 1
                  ELSE IF (ibuf(6) == 7) THEN
                     !                 space-time dataset
                     dcnt(7) = dcnt(7) + 1
                     IF (outlev >= 2) THEN
                        WRITE(10, 99034)
                        99034 FORMAT("         CHECKING SPACE TIME GROUPS")
                     END IF
                     CALL chkspt(wdmfl, clen, cbuf, pdat, pdatv, outlev, ibuf, revfg)
                  ELSE IF (ibuf(6) == 8) THEN
                     !                 attribute dataset
                     dcnt(8) = dcnt(8) + 1
                     !                 check cluster
                     IF (outlev >= 2) THEN
                        WRITE(10, 99035)
                        99035 FORMAT("         CHECKING ATTRIBUTE GROUPS")
                     END IF
                     CALL chkatr(wdmfl, clen, cbuf, pdat, pdatv, cdsn, outlev, prec, poff, ibuf, &
                           & revfg)
                  ELSE IF (ibuf(6) == 9) THEN
                     dcnt(9) = dcnt(9) + 1
                     !                 message dataset, check cluster
                     IF (outlev >= 2) THEN
                        WRITE(10, 99036)
                        99036 FORMAT("         CHECKING MESSAGE GROUPS")
                     END IF
                     CALL chkmes(wdmfl, clen, cbuf, pdat, pdatv, cdsn, outlev, prec, poff, ibuf, &
                           & revfg)
                  END IF

                  IF (revfg/=0) THEN
                     WRITE(*, 99037)
                     WRITE(10, 99037)
                     !                 clear out used rec buffer
                     DO k = 1, clen
                        userec(cbuf(k)) = 0
                     END DO
                  END IF
                  IF (revfg == 0) EXIT Loop_3_1
               END DO Loop_3_1
            END IF
         END IF
         CYCLE
         !           very bad news, read error on dsn label record
         420 WRITE(*, 99018) cdsn, doff(j)
         WRITE(10, 99018) cdsn, doff(j)
      END DO
      CYCLE
      !         very bad news, read error on directory record
      450 WRITE(*, 99019) drec(i), i
      WRITE(10, 99019) drec(i), i
   END DO

   DO i = 1, 512
      ubuf(i) = 0
   END DO

   !     look for missing recs in chains
   WRITE(*, 99040)
   WRITE(10, 99040)
   donfre = 0
   miscnt = 0
   DO i = 1, maxrec
      IF (userec(i) == 0) THEN
         !         missing record
         miscnt = miscnt + 1
         READ(wdmfl, REC=i)(ibuf(k), k = 1, 4)
         IF (ibuf(1) == 0 .AND. ibuf(3) == 0 .AND. ibuf(4) == 0) THEN
            !           put this in the free rec chain
            addfre = 1
         ELSE
            WRITE(*, 99029) i, (ibuf(k), k = 1, 4)
            WRITE(10, 99029) i, (ibuf(k), k = 1, 4)
            IF (updflg == 1) THEN
               WRITE(*, *) "ADD THIS REC TO FREE RECORD CHAIN?"
               READ(*, 99002) ans
               99002 FORMAT(a1)
               IF (ans == "Y" .OR. ans == "y") THEN
                  addfre = 1
               ELSE
                  addfre = 0
               END IF
            ELSE
               !             dont add it
               addfre = 0
            END IF
         END IF
         IF (addfre == 1) THEN
            WRITE(wdmfl, REC=i) ubuf
            READ(wdmfl, REC=lstfre) ubuf
            ubuf(2) = i
            WRITE(wdmfl, REC=lstfre) ubuf
            ubuf(2) = 0
            lstfre = i
            WRITE(*, 99038) i
            WRITE(10, 99038) i
            donfre = 1
         END IF
      END IF
   END DO
   !     map of record usage
   WRITE(*, 99045)
   WRITE(10, 99045)
   DO i = 1, maxrec, 10
      j = i + 9
      IF (j > maxrec) j = maxrec
      WRITE(*, 99046) i, j, (userec(k), k = i, j)
      WRITE(10, 99046) i, j, (userec(k), k = i, j)
   END DO

   IF (donfre/=0) THEN
      !       revised free record chain
      DO i = 1, maxrec
         userec(i) = 0
      END DO
      chflg = 1
      recid = -2
      CALL chain(wdmfl, frerec, chflg, maxrec, recid, updflg, PCHNLN, userec, cbuf, i)
      WRITE(*, 99014)(cbuf(j), j = 1, i)
      WRITE(10, 99014)(cbuf(j), j = 1, i)
   END IF

   IF (miscnt == 0) THEN
      !       no records missing from chains
      WRITE(*, 99039)
      WRITE(10, 99039)
   END IF

   !     check dsn counts
   miscnt = 0
   WRITE(*, 99042)
   WRITE(10, 99042)
   DO i = 1, 9
      IF (dcnt(i)/=ldcnt(i)) THEN
         !         problem, counts dont match
         miscnt = miscnt + 1
         WRITE(*, 99043) i, dcnt(i), ldcnt(i)
         WRITE(10, 99043) i, dcnt(i), ldcnt(i)
      END IF
   END DO

   IF (miscnt == 0) THEN
      !       good news
      WRITE(*, 99044)
      WRITE(10, 99044)
   END IF

   WRITE(*, 99047)
   99047 FORMAT(//, ' ** NOTE - SEE FILE "DUMP.OUT" FOR MORE INFORMATION')
   RETURN
   500 WRITE(*, *) " ERROR OPENING WDM FILE"
   STOP
   99003 FORMAT(" WDM FILE: ", a64, /, "   MAXREC      :", i8, /, "   FREREC      :", i8, /)
   99005 FORMAT(" COUNT OF DATASETS BY TYPE", /, "   1-TIMESERIES:", i8, /, "   2-TABLE     :", i8,&
         & /, "   3-SCHEMATIC :", i8, /, "   4-PROJECT   :", i8, /, "   5-VECTOR    :", i8, /, &
         &"   6-RASTOR    :", i8, /, "   7-SPACE-TIME:", i8, /, "   8-ATTRIBUTE :", i8, /, &
         &"   9-MESSAGE   :", i8, /)
   99007 FORMAT(" ATTRIBUTE 443/444 FIXED FLAG IS ", i8, /)
   99008 FORMAT(/, " LOOKING FOR DIRECTORY RECORDS")
   99009 FORMAT(/, " CHAIN OF ", a10, " DATASETS:", 8I8)
   99010 FORMAT(30X, 8I8)
   99011 FORMAT(/" **** PROBLEM **** DATASET IN CHAIN NOT FOUND:", i8)
   99012 FORMAT("   FOUND DIR REC: ", i8, " ON PHYS REC", i8, " FOR DSN:", i8, " - ", i8)
   99013 FORMAT(" END SEARCH FOR DIRECTORY RECORDS", /)
   99014 FORMAT(/, " FREE REC CHN : ", 12I8, /, (16X, 12I8))
   99015 FORMAT(/, " NO FREE RECORDS ARE CURRENTLY AVAILABLE")
   99016 FORMAT(/, " DSN: ", i8, "    TYPE: ", i1, "-", a10, "     LENGTH:", i8)
   99017 FORMAT(/, " **** PROBLEM ****  EXPECTING DSN:", i8, " FOUND:", i8)
   99018 FORMAT(/, " ***** BIG PROBLEM *****  READ ERROR FROM WDM ON REC:", i8, &
         &" FOR LABEL OF DSN: ", i8)
   99019 FORMAT(/, " ***** BIG PROBLEM *****  READ ERROR FROM WDM ON REC:", i8, &
         " FOR DIRECTORY:", &
         & i8)
   99026 FORMAT("                   NAME: ", 4X, a6, /, "                  VALUE: ", 20A4)
   99027 FORMAT("                   NAME: ", 4X, a6, /, "                  VALUE: ", i10)
   99029 FORMAT(" **** PROBLEM **** REC OUT OF CHAIN:", i8, " PB,PF,SB,SF: ", 4I8)
   99030 FORMAT(" **** PROBLEM **** FRE REC PT NOT LAST REC:", i8)
   99037 FORMAT(" #### ATTEMPT TO REVISE CHAIN ####")
   99038 FORMAT(" #### RECORD ADDED TO FREE CH ####", i8)
   99039 FORMAT(/, "    FOUND NO RECORDS MISSING FROM CHAINS")
   99040 FORMAT(//, " LOOKING FOR MISSING RECORDS IN CHAINS")
   99042 FORMAT(//, " CHECKING DATASET COUNTS")
   99043 FORMAT(" **** PROBLEM ***  TYPE:", i8, " COUNTS DO NOT MATCH:", 2I8)
   99044 FORMAT("    ALL DATASET COUNTS MATCH")
   99045 FORMAT(/, " MAP OF RECORD USAGE")
   99046 FORMAT(1X, i8, " - ", i8, ":", 2X, 10I8)

END SUBROUTINE basic


!!proprietary or closed source code

SUBROUTINE chain(Wdmfl, Fstrec, Chflg, Maxrec, Recid, Updflg, Pchnln, Userec, Cbuf, Numrec)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     determine chain of records

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Fstrec
   INTEGER, INTENT(IN) :: Chflg
   INTEGER, INTENT(IN) :: Maxrec
   INTEGER, INTENT(IN) :: Recid
   INTEGER, INTENT(IN) :: Updflg
   INTEGER, INTENT(IN) :: Pchnln
   INTEGER, INTENT(INOUT), DIMENSION(Maxrec) :: Userec
   INTEGER, INTENT(OUT), DIMENSION(Pchnln) :: Cbuf
   INTEGER, INTENT(INOUT) :: Numrec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     FSTREC - First record in chain
   !     CHFLG  - check flag, 1 - forward only, 2 - forward and back
   !     MAXREC - maximum record on WDM file
   !     RECID  - record id
   !     UPDFLG - update flag
   !     PCHNLN - max length of record chain
   !     USEREC - record usage accumulator
   !     CBUF   - buffer to store record numbers of chain in
   !     NUMREC - number of records in chain

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: ans
   INTEGER :: i, lstrec, nxtrec
   INTEGER, DIMENSION(2) :: ptb, ptf
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   nxtrec = Fstrec
   Numrec = 0
   ptb(Chflg) = 0
   Loop_1_1: DO
      READ(Wdmfl, REC=nxtrec)(ptb(i), ptf(i), i = 1, 2)
      Numrec = Numrec + 1
      IF (Numrec <= Pchnln) THEN
         !         save next record in chain
         Cbuf(Numrec) = nxtrec
      ELSE
         WRITE(*, 99004) Numrec, Recid
         WRITE(10, 99004) Numrec, Recid
      END IF
      IF (Chflg == 2) THEN
         IF (Numrec > 1 .AND. lstrec/=ptb(Chflg)) THEN
            !           bad back pointer
            WRITE(*, 99003) nxtrec, ptb(Chflg)
            WRITE(10, 99003) nxtrec, ptb(Chflg)
            IF (Updflg == 1) THEN
               WRITE(*, *) "ATTEMPT TO CORRECT(0 FP PREV REC)?"
               READ(*, 99001) ans

               !     + + + INPUT FORMATS + + +
               99001 FORMAT(a1)
               IF (ans == "Y") THEN
                  READ(Wdmfl, REC=lstrec) tbuf
                  tbuf(4) = 0
                  WRITE(Wdmfl, REC=lstrec) tbuf
                  nxtrec = 0
               END IF
            END IF
         END IF
      END IF
      IF (nxtrec/=0) THEN
         IF (Userec(nxtrec) == 0) THEN
            Userec(nxtrec) = Recid
            lstrec = nxtrec
            nxtrec = ptf(Chflg)
         ELSE
            WRITE(*, 99002) Userec(nxtrec)
            WRITE(10, 99002) Userec(nxtrec)
            nxtrec = 0
         END IF
      END IF
      IF (nxtrec <= 0) EXIT Loop_1_1
   END DO Loop_1_1

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(" **** PROBLEM **** RECORD ALREADY IN CHAIN:", i8)
   99003 FORMAT(" **** PROBLEM **** BAD BACK POINTER,CUR,BK:", 2I8)
   99004 FORMAT(" ** NOTE ** TOO MANY RECORDS (", i8, ") FOR WDMRX IN DSN", i8)

END SUBROUTINE chain


!!proprietary or closed source code

SUBROUTINE chktim(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Cdsn, Outlev, Frec, Foff, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a timeseries data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Cdsn
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Frec
   INTEGER, INTENT(IN) :: Foff
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     CDSN   - Data set number of current dataset
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     FREC   - Free record pointer from label
   !     FOFF   - Free record offset from label
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ccmp, cnov, cqua, ctst, ctun, donfg, grpcnt, i, j, k, l, matrec, nskp, poff, pos, &
         & prec, psa, saind, tgroup, tstep
   INTEGER, DIMENSION(6) :: cdat, gdat, ndat, sdat, tdat
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: timchk, wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL copyi, timadd, wbcwsp, wdatsp, wdptsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tgroup = 6
   tstep = 1
   tdat(1) = 1899
   tdat(2) = 1
   tdat(3) = 1
   tdat(4) = 0
   tdat(5) = 0
   tdat(6) = 0
   gdat(5) = 0
   gdat(6) = 0
   !     pointer to search attributes
   psa = Ibuf(10)

   IF (psa > 0 .AND. psa <= 512) THEN
      !       search attributes available
      DO i = 1, 4
         saind = i + 26
         pos = wdsasv(saind, Ibuf)
         !           update base yr,mo,dy, or hr if available
         IF (pos > 0) tdat(i) = Ibuf(pos)
      END DO

      saind = 34
      pos = wdsasv(saind, Ibuf)
      !         update if available
      IF (pos > 0) tgroup = Ibuf(pos)
   ELSE
      !       problem with search attribute pointer
      WRITE(10, 99002) psa
      99002 FORMAT(" **** PROBLEM **** POINTER TO SEARCH ATTR :", i8)
   END IF

   IF (Outlev > 0) THEN
      WRITE(10, 99003) tgroup, tdat
      99003 FORMAT(8X, " TGROUP:   ", i8, /, 8X, " BASE DATE:", i8, 5I3)
   END IF

   !     assume data ends at free record, position
   prec = Frec
   poff = Foff
   nskp = 0

   grpcnt = 0
   k = Pdat + 1
   Loop_1_1: DO
      k = k + 1
      IF (Ibuf(k)/=0) THEN
         !         an active group
         grpcnt = grpcnt + 1
         i = k - Pdat - 2
         CALL timadd(tdat, tgroup, tstep, i, sdat)
         CALL wdptsp(Ibuf(k), prec, poff)
         matrec = 0
         DO l = 1, Clen
            IF (Cbuf(l) == prec) matrec = Cbuf(l)
         END DO
         READ(Wdmfl, REC=prec, ERR=20) tbuf
         20 CALL wdatsp(tbuf(poff), gdat)
         IF (matrec == 0) THEN
            !           problem group starting record not in chain for this dataset
            WRITE(*, 99001) prec, i, (sdat(j), j = 1, 4)
            WRITE(10, 99001) prec, i, (sdat(j), j = 1, 4)
            IF (tbuf(3) == Cbuf(Clen)) THEN
               !             back pointer is right, fix it
               READ(Wdmfl, REC=Cbuf(Clen)) tbuf
               tbuf(4) = prec
               WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
               WRITE(*, 99006) Cbuf(Clen)
               WRITE(10, 99006) Cbuf(Clen)
               Revfg = 1
            END IF
         ELSE
            IF (timchk(sdat, gdat)/=0) THEN
               !             dates dont match
               WRITE(*, 99004) gdat, i, sdat
               WRITE(10, 99004) gdat, i, sdat
            ELSE IF (Outlev >= 2) THEN
               WRITE(10, 99007) i, gdat
               99007 FORMAT(8X, " GROUP #:", i4, "  HAS VALID DATES: ", i8, 5I3)
            END IF
            !           determine start of next group
            i = 1
            CALL timadd(gdat, tgroup, tstep, i, ndat)
            !           chk blocks
            nskp = 1
            donfg = 0
            30 poff = poff + nskp
            IF (poff == 512) poff = 513
            IF (poff > 5000) THEN
               !               bad offset
               WRITE(*, 99005) prec, poff, nskp
               WRITE(10, 99005) prec, poff, nskp
               !               force done
               poff = 1
               tbuf(poff) = 0
               nskp = 0
            ELSE IF (poff > 512) THEN
               !               need the next record
               prec = tbuf(4)
               poff = poff - 508
               IF (Outlev >= 3) THEN
                  WRITE(10, 99008) prec, poff
                  99008 FORMAT(12X, " NEW RECORD:", i8, " OFFSET:", i4)
               END IF
               READ(Wdmfl, REC=prec, ERR=40) tbuf
            END IF
            40 IF (tbuf(poff) > 0) THEN
               !               chk this block
               CALL wbcwsp(tbuf(poff), cnov, ctst, ctun, ccmp, cqua)
               IF (ccmp == 0) THEN
                  !                 uncompressed
                  nskp = cnov + 1
               ELSE
                  !                 compressed
                  nskp = 2
               END IF
               CALL timadd(sdat, ctun, ctst, cnov, cdat)
               IF (Outlev >= 3) THEN
                  WRITE(10, 99009) prec, poff, cnov, ctst, ctun, ccmp, cqua, nskp, sdat
                  99009 FORMAT(12X, " BLOCK REC :", i8, " OFF:", i4, " NOV:", i6, " TST:", i4, &
                        " TUN:", &
                        & i4, " CMP:", i2, " QUA:", i3, " NSKP:", i6, " DAT:", i5, 5I3)
               END IF
               !               update current date
               CALL copyi(6, cdat, sdat)
               !                 all done this group
               IF (timchk(sdat, ndat) <= 0) donfg = 1
            ELSE
               !               all done
               donfg = 1
            END IF
            IF (donfg == 0) GOTO 30
            IF (Outlev >= 3) THEN
               !             show end of group
               WRITE(10, 99010) sdat
               99010 FORMAT(12X, " END OF GROUP AT:", i5, 5I3)
            END IF
         END IF
      END IF
      IF (Revfg/=0 .OR. k >= Pdatv - 1) THEN
         WRITE(10, 99011) grpcnt
         99011 FORMAT(12X, " COUNT OF GROUPS:", i8)
         !     update to where free position is
         poff = poff + nskp
         IF (poff > 512) THEN
            !       need the next record
            prec = tbuf(4)
            poff = poff - 508
         END IF

         IF (prec/=Frec .OR. poff/=Foff) THEN
            !       data ends at wrong spot (may be ok)
            IF (Outlev == 0) THEN
               !         show what dsn
               WRITE(*, 99014) Cdsn
               WRITE(10, 99014) Cdsn
            END IF
            IF (poff == 512 .AND. Foff == 511) THEN
               !         ok, we dont allow ending on 512
               WRITE(*, 99012) prec, poff, Frec, Foff
               WRITE(10, 99012) prec, poff, Frec, Foff
            ELSE
               !         not an ok situation
               WRITE(*, 99013) prec, poff, Frec, Foff
               WRITE(10, 99013) prec, poff, Frec, Foff
            END IF
         END IF
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 6I8)
   99004 FORMAT(" **** PROBLEM **** NO DATE MATCH, DIR DATE:", i8, 5I3, /, "         GRP:", i6, &
         &"               DAT DATE:", i8, 5I3)
   99005 FORMAT(" **** PROBLEM **** REC,OFFSET,SKIP:", 3I10)
   99006 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)
   99012 FORMAT(" *    NOTICE     * DATA ENDS AT:", 2I8, " EXPECTED:", 2I8)
   99013 FORMAT(" **** PROBLEM **** DATA ENDS AT:", 2I8, " EXPECTED:", 2I8)
   99014 FORMAT(/, " DSN: ", i5)

END SUBROUTINE chktim


!!proprietary or closed source code

SUBROUTINE chktab(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Outlev, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a table data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aspa, i, k, l, matrec, poff, prec, tabdim, tabid, tgrp, tind, tqnu, trow, tspa
   CHARACTER(1), DIMENSION(2) :: mfid
   CHARACTER(16) :: mtbnam
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wtbdsp, wtbisp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Revfg = 0
   k = Pdat + 1
   i = 0
   Loop_1_1: DO
      i = i + 1
      k = k + 1
      IF (Ibuf(k)/=0) THEN
         !         split label info word to check for type and attribute match
         WRITE(mtbnam, 99004) Ibuf(k), Ibuf(k + 1), Ibuf(k + 2), Ibuf(k + 3)
         99004 FORMAT(4A4)
         k = k + 4
         tabid = Ibuf(k)
         CALL wtbisp(tabid, mfid, tgrp, tqnu)
         k = k + 1
         tabdim = Ibuf(k)
         CALL wtbdsp(tabdim, tind, trow, tspa, aspa)
         k = k + 1
         CALL wdptsp(Ibuf(k), prec, poff)
         matrec = 0
         DO l = 1, Clen
            IF (Cbuf(l) == prec) matrec = Cbuf(l)
         END DO
         READ(Wdmfl, REC=prec, ERR=20) tbuf
         20 IF (matrec == 0) THEN
            WRITE(*, 99001) i, prec, poff, mtbnam, tabid, tabdim
            WRITE(10, 99001) i, prec, poff, mtbnam, tabid, tabdim
            IF (tbuf(3) == Cbuf(Clen)) THEN
               !             back pointer is right, fix it
               READ(Wdmfl, REC=Cbuf(Clen)) tbuf
               tbuf(4) = prec
               WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
               WRITE(*, 99002) Cbuf(Clen)
               WRITE(10, 99002) Cbuf(Clen)
               Revfg = 1
            END IF
         ELSE IF (Outlev >= 2) THEN
            WRITE(10, 99003) i, prec, poff, mtbnam, mfid, tgrp, tqnu, tind, trow, tspa, aspa
            99003 FORMAT(8X, " GROUP #:", i8, " IS AT", 2I6, " NAME: ", a16, /, 12X, "MFID:  ", 2A1&
                  , &
                  &" TGRP:", i4, " TQNU:", i4, /, 12X, "TIND:", i4, " TROW:", i4, " TSPA:", i4, &
                  &" ASPA:", i4)
         END IF
      END IF
      IF (Revfg/=0 .OR. k >= Pdatv - 2) EXIT Loop_1_1
   END DO Loop_1_1

   !     + + + FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 3I8, 1X, a16, 2I12)
   99002 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)

END SUBROUTINE chktab


!!proprietary or closed source code

SUBROUTINE chkmes(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Cdsn, Outlev, Frec, Foff, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a message data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Cdsn
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Frec
   INTEGER, INTENT(IN) :: Foff
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     CDSN   - Data set number of current dataset
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     FREC   - Free record pointer from label
   !     FOFF   - Free record offset from label
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: class, i, id, ilen, k, l, matrec, order, poff, pos, prec, psa, saind
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdsasv

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdptsp, wmsbcs

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   psa = Ibuf(10)
   IF (psa > 0 .AND. psa <= 512) THEN
      !       search attributes available
      saind = 263
      pos = wdsasv(saind, Ibuf)
      IF (pos == 0) THEN
         !         old messie used wrong index
         saind = 260
         pos = wdsasv(saind, Ibuf)
      END IF
      IF (pos > 0) THEN
         !         group name exists
         WRITE(10, 99005) Ibuf(pos), Ibuf(pos + 1)
         99005 FORMAT(8X, " CLUSTER: ", 2A4)
      END IF
   ELSE
      !       problem with search attribute pointer
      WRITE(10, 99002) psa
      99002 FORMAT(" **** PROBLEM **** POINTER TO SEARCH ATTR :", i8)
   END IF

   k = Pdat + 1
   i = 0
   100 i = i + 1
   k = k + 1
   IF (Ibuf(k)/=0) THEN
      CALL wdptsp(Ibuf(k), prec, poff)
      matrec = 0
      DO l = 1, Clen
         IF (Cbuf(l) == prec) matrec = Cbuf(l)
      END DO
      READ(Wdmfl, REC=prec, ERR=150) tbuf
      150 IF (matrec == 0) THEN
         WRITE(*, 99001) i, prec, poff
         WRITE(10, 99001) i, prec, poff
         IF (tbuf(3) == Cbuf(Clen)) THEN
            !             back pointer is right, fix it
            READ(Wdmfl, REC=Cbuf(Clen)) tbuf
            tbuf(4) = prec
            WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
            WRITE(*, 99003) Cbuf(Clen)
            WRITE(10, 99003) Cbuf(Clen)
            Revfg = 1
         END IF
      ELSE
         IF (Outlev >= 2) THEN
            WRITE(10, 99004) i, prec, poff
            99004 FORMAT(8X, " GROUP #:", i4, " IS AT", 2I8)
         END IF
         !           check blocks
         ilen = -1
         160 poff = poff + ilen + 1
         IF (poff > 512) THEN
            !                 need the next record
            170 prec = tbuf(4)
            poff = poff - 508
            IF (Outlev >= 3) THEN
               WRITE(10, 99006) prec, poff
               99006 FORMAT(12X, " NEW RECORD:", i8, " OFFSET:", i4)
            END IF
            READ(Wdmfl, REC=prec, ERR=180) tbuf
            180 IF (poff > 512) GOTO 170
         END IF
         IF (tbuf(poff) > 0) THEN
            !               check this block
            CALL wmsbcs(tbuf(poff), class, id, order, ilen)
            !               adjust length to words
            l = ilen / 4
            IF (mod(ilen, 4) > 0) l = l + 1
            IF (Outlev >= 3) THEN
               WRITE(10, 99007) prec, poff, class, id, order, ilen, l
               99007 FORMAT(12X, " BLOCK REC:", i8, " OFF:", i4, " CLASS:", i3, " ID:", i3, &
                     " ORDER:", &
                     & i3, " BLEN:", i5, " WLEN:", i5)
            END IF
            ilen = l
         ELSE
            !               all done
            ilen = 0
         END IF
         IF (ilen > 0) GOTO 160
      END IF
   END IF
   IF (Revfg == 0 .AND. k < Pdatv - 2) GOTO 100

   poff = poff + 1
   IF (poff > 512) THEN
      !       need the next record
      prec = tbuf(4)
      poff = poff - 508
   END IF

   IF (prec/=Frec .OR. poff/=Foff) THEN
      !       data ends at wrong spot
      IF (Outlev == 0) THEN
         !         show what dsn
         WRITE(*, 99009) Cdsn
         WRITE(10, 99009) Cdsn
      END IF
      WRITE(*, 99008) prec, poff, Frec, Foff
      WRITE(10, 99008) prec, poff, Frec, Foff
   END IF

   !     + + + FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 3I8)
   99003 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)
   99008 FORMAT(" **** PROBLEM **** DATA ENDS AT:", 2I8, " EXPECTED:", 2I8)
   99009 FORMAT(/, " DSN: ", i5)

END SUBROUTINE chkmes


!!proprietary or closed source code

SUBROUTINE chkvec(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Cdsn, Outlev, Frec, Foff, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a vector data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Cdsn
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Frec
   INTEGER, INTENT(IN) :: Foff
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     CDSN   - Data set number of current dataset
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     FREC   - Free record pointer from label
   !     FOFF   - Free record offset from label
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, idum, ilen, ival, k, l, latt1, latt2, lid, ltype, matrec, poff, prec
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdlbsp, wdlisp, wdptsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   k = Pdat + 1
   i = 0
   100 i = i + 1
   k = k + 1
   IF (Ibuf(k)/=0) THEN
      !         split label info word to check for type and attribute match
      CALL wdlisp(Ibuf(k), ltype, latt1, latt2, idum)
      k = k + 1
      CALL wdptsp(Ibuf(k), prec, poff)
      matrec = 0
      DO l = 1, Clen
         IF (Cbuf(l) == prec) matrec = Cbuf(l)
      END DO
      READ(Wdmfl, REC=prec, ERR=150) tbuf
      150 IF (matrec == 0) THEN
         WRITE(*, 99001) i, prec, poff, ltype, latt1, latt2, idum
         WRITE(10, 99001) i, prec, poff, ltype, latt1, latt2, idum
         IF (tbuf(3) == Cbuf(Clen)) THEN
            !             back pointer is right, fix it
            READ(Wdmfl, REC=Cbuf(Clen)) tbuf
            tbuf(4) = prec
            WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
            WRITE(*, 99002) Cbuf(Clen)
            WRITE(10, 99002) Cbuf(Clen)
            Revfg = 1
         END IF
      ELSE
         IF (Outlev >= 2) THEN
            WRITE(10, 99003) i, prec, poff, ltype, latt1, latt2, idum
            99003 FORMAT(8X, " GROUP #:", i8, " IS AT", 2I8, " ATTR:", 4I8)
         END IF
         !           chk blocks
         ilen = 0
         160 poff = poff + ilen + 1
         IF (poff > 512) THEN
            !                 need the next record
            170 prec = tbuf(4)
            poff = poff - 508
            IF (Outlev >= 3) THEN
               WRITE(10, 99004) prec, poff
               99004 FORMAT(12X, " NEW RECORD:", i8, " OFFSET:", i4)
            END IF
            READ(Wdmfl, REC=prec, ERR=180) tbuf
            180 IF (poff > 512) GOTO 170
         END IF
         IF (tbuf(poff) > 0) THEN
            !               chk this block
            CALL wdlbsp(tbuf(poff), lid, idum, ival, ilen)
            IF (Outlev >= 3) THEN
               WRITE(10, 99005) prec, poff, lid, idum, ival, ilen
               99005 FORMAT(12X, " BLOCK REC :", i8, " OFF:", i4, " LID:", i8, " IDUM:", i8, &
                     " IVAL:", &
                     & i6, " ILEN:", i6)
            END IF
         ELSE
            !               all done
            ilen = 0
         END IF
         IF (ilen > 0) GOTO 160
      END IF
   END IF
   IF (Revfg == 0 .AND. k < Pdatv - 2) GOTO 100

   poff = poff + 1
   IF (poff > 512) THEN
      !       need the next record
      prec = tbuf(4)
      poff = poff - 508
   END IF

   IF (prec/=Frec .OR. poff/=Foff) THEN
      !       data ends at wrong spot
      IF (Outlev == 0) THEN
         !         show what dsn
         WRITE(*, 99007) Cdsn
         WRITE(10, 99007) Cdsn
      END IF
      WRITE(*, 99006) prec, poff, Frec, Foff
      WRITE(10, 99006) prec, poff, Frec, Foff
   END IF

   !     + + + FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 7I8)
   99002 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)
   99006 FORMAT(" **** PROBLEM **** DATA ENDS AT:", 2I8, " EXPECTED:", 2I8)
   99007 FORMAT(/, " DSN: ", i5)

END SUBROUTINE chkvec


!!proprietary or closed source code

SUBROUTINE chkspt(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Outlev, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a space time data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: gnov, gtst, gtun, i, k, l, matrec, poff, prec
   INTEGER, DIMENSION(6) :: gsdat
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wdatsp, wdptsp, wstgsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Revfg = 0
   k = Pdat + 1
   i = 0
   Loop_1_1: DO
      i = i + 1
      k = k + 1
      IF (Ibuf(k)/=0) THEN
         CALL wdatsp(Ibuf(k), gsdat)
         k = k + 1
         CALL wstgsp(Ibuf(k), gsdat(5), gsdat(6), gtun, gtst, gnov)
         k = k + 1
         CALL wdptsp(Ibuf(k), prec, poff)
         DO l = 1, Clen
            IF (Cbuf(l) == prec) matrec = Cbuf(l)
         END DO
         READ(Wdmfl, REC=prec, ERR=20) tbuf
         20 IF (matrec == 0) THEN
            WRITE(*, 99001) i, prec, poff, gsdat, gtun, gtst, gnov
            WRITE(10, 99001) i, prec, poff, gsdat, gtun, gtst, gnov
            IF (tbuf(3) == Cbuf(Clen)) THEN
               !             back pointer is right, fix it
               READ(Wdmfl, REC=Cbuf(Clen)) tbuf
               tbuf(4) = prec
               WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
               WRITE(*, 99002) Cbuf(Clen)
               WRITE(10, 99002) Cbuf(Clen)
               Revfg = 1
            END IF
         ELSE IF (Outlev >= 2) THEN
            WRITE(*, 99003) i, prec, poff, gsdat, gtun, gtst, gnov
            WRITE(10, 99003) i, prec, poff, gsdat, gtun, gtst, gnov
         END IF
      END IF
      IF (Revfg/=0 .OR. k >= Pdatv - 2) EXIT Loop_1_1
   END DO Loop_1_1

   !     + + + FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 3I8, 1X, 9I8)
   99002 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)
   99003 FORMAT(8X, " GROUP #:", i8, " IS AT", 2I8, " START:", i5, 5I3, " GTUN:", i5, " GTST:", i5,&
         &" GNOV:", i5)

END SUBROUTINE chkspt


!!proprietary or closed source code

SUBROUTINE chkatr(Wdmfl, Clen, Cbuf, Pdat, Pdatv, Cdsn, Outlev, Frec, Foff, Ibuf, Revfg)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check groups and blocks of a attribute data set

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmfl
   INTEGER, INTENT(IN) :: Clen
   INTEGER, INTENT(IN), DIMENSION(Clen) :: Cbuf
   INTEGER, INTENT(IN) :: Pdat
   INTEGER, INTENT(IN) :: Pdatv
   INTEGER, INTENT(IN) :: Cdsn
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Frec
   INTEGER, INTENT(IN) :: Foff
   INTEGER, DIMENSION(512) :: Ibuf
   INTEGER, INTENT(INOUT) :: Revfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMFL  - Fortran unit number of the WDM file
   !     CLEN   - Length of record chain
   !     CBUF   - Record numbers in record chain
   !     PDAT   - Pointer to data group pointers
   !     PDATV  - Pointer to start of data values
   !     CDSN   - Data set number of current dataset
   !     OUTLEV - Output level (0-WDM,1-DSN,2-GRP,3-BLK)
   !     FREC   - Free record pointer from label
   !     FOFF   - Free record offset from label
   !     IBUF   - Data set label
   !     REVFG  - Revisions made flag

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: aind, atlen, attyp, atupd, atuswd, i, id, ilen, itmp, k, l, matrec, poff, prec
   CHARACTER(6) :: atnam
   INTEGER, DIMENSION(10) :: atuse
   INTEGER, DIMENSION(512) :: tbuf

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wattsp, wattus, watwds, wdptsp

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   k = Pdat + 1
   i = 0
   100 i = i + 1
   k = k + 1
   IF (Ibuf(k)/=0) THEN
      !         start of name
      itmp = Ibuf(k)
      k = k + 1
      DO l = 1, 6
         atnam(l:l) = char(mod(itmp, 256))
         IF (l == 4) THEN
            !             end of name and index number
            CALL watwds(Ibuf(k), itmp, aind)
            k = k + 1
         ELSE
            itmp = itmp / 256
         END IF
      END DO
      !         location of details
      CALL wdptsp(Ibuf(k), prec, poff)
      !         attribute specs
      k = k + 1
      CALL wattsp(Ibuf(k), attyp, atlen, atuswd, atupd)
      CALL wattus(atuswd, atuse)

      matrec = 0
      DO l = 1, Clen
         IF (Cbuf(l) == prec) matrec = Cbuf(l)
      END DO
      READ(Wdmfl, REC=prec, ERR=150) tbuf
      150 IF (matrec == 0) THEN
         WRITE(*, 99001) i, prec, poff
         WRITE(10, 99001) i, prec, poff
         IF (tbuf(3) == Cbuf(Clen)) THEN
            !             back pointer is right, fix it
            READ(Wdmfl, REC=Cbuf(Clen)) tbuf
            tbuf(4) = prec
            WRITE(Wdmfl, REC=Cbuf(Clen)) tbuf
            WRITE(*, 99002) Cbuf(Clen)
            WRITE(10, 99002) Cbuf(Clen)
            Revfg = 1
         END IF
      ELSE
         IF (Outlev >= 2) THEN
            WRITE(10, 99003) i, prec, poff, atnam, aind, attyp, atlen, atuse, atupd
            99003 FORMAT(8X, " GROUP #:", i8, " IS AT", 2I8, " NAME: ", a6, " INDEX:", i5, &
                  " TYPE:", &
                  & i2, " LEN:", i3, " USWD:", 10I1, " UPDATE:", i3)
         END IF
         !           check blocks
         ilen = -1
         160 poff = poff + ilen + 1
         IF (poff > 512) THEN
            !                 need the next record
            170 prec = tbuf(4)
            poff = poff - 508
            IF (Outlev >= 3) THEN
               WRITE(10, 99004) prec, poff
               99004 FORMAT(12X, " NEW RECORD:", i8, " OFFSET:", i4)
            END IF
            READ(Wdmfl, REC=prec, ERR=180) tbuf
            180 IF (poff > 512) GOTO 170
         END IF
         IF (tbuf(poff) > 0) THEN
            !               check this block
            CALL watwds(tbuf(poff), id, ilen)
            !               adjust length to words
            l = ilen / 4
            IF (mod(ilen, 4) > 0) l = l + 1
            IF (Outlev >= 3) THEN
               WRITE(10, 99005) prec, poff, id, ilen, l
               99005 FORMAT(12X, " BLOCK REC:", i8, " OFF:", i4, " ID:", i3, " BLEN:", i5, &
                     " WLEN:", &
                     & i5)
            END IF
            ilen = l
         ELSE
            !               all done
            ilen = 0
         END IF
         IF (ilen > 0) GOTO 160
      END IF
   END IF
   IF (Revfg == 0 .AND. k < Pdatv - 2) GOTO 100

   poff = poff + 1
   IF (poff > 512) THEN
      !       need the next record
      prec = tbuf(4)
      poff = poff - 508
   END IF

   IF (prec/=Frec .OR. poff/=Foff) THEN
      !       data ends at wrong spot
      IF (Outlev == 0) THEN
         !         show what dsn
         WRITE(*, 99007) Cdsn
         WRITE(10, 99007) Cdsn
      END IF
      WRITE(*, 99006) prec, poff, Frec, Foff
      WRITE(10, 99006) prec, poff, Frec, Foff
   END IF

   !     + + + FORMATS + + +
   99001 FORMAT(" **** PROBLEM **** GRP STR REC NOT IN CHN :", 3I8)
   99002 FORMAT(" #### ATTEMPT TO INCLUDE GRP STR IN CHN ####", i8)
   99006 FORMAT(" **** PROBLEM **** DATA ENDS AT:", 2I8, " EXPECTED:", 2I8)
   99007 FORMAT(/, " DSN: ", i5)

END SUBROUTINE chkatr


!!proprietary or closed source code

SUBROUTINE chkdir(Maxrec, Doff, Dbuf)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     check directory records

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Maxrec
   INTEGER, INTENT(IN) :: Doff
   INTEGER, INTENT(IN), DIMENSION(512) :: Dbuf

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MAXREC - maximum record on WDM file
   !     DOFF   - directory offset
   !     DBUF   - directory record contents

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER, DIMENSION(4) :: dsnfnd, dsnrec
   INTEGER :: i, j, k

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 0
   DO j = 5, 504
      !       loop for each possible dataset
      IF (Dbuf(j) > 0) THEN
         !         process a dataset
         i = i + 1
         dsnfnd(i) = Doff + j - 4
         dsnrec(i) = Dbuf(j)
         IF (i == 4) THEN
            WRITE(*, 99001)(dsnfnd(k), dsnrec(k), k = 1, i)
            WRITE(10, 99001)(dsnfnd(k), dsnrec(k), k = 1, i)
            i = 0
         END IF
      END IF
   END DO

   IF (i > 0) THEN
      !       clear out final stuff
      WRITE(*, 99001)(dsnfnd(k), dsnrec(k), k = 1, i)
      WRITE(10, 99001)(dsnfnd(k), dsnrec(k), k = 1, i)
   END IF

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("     DSN,REC:", 4(i6, i8, 2X))

END SUBROUTINE chkdir
