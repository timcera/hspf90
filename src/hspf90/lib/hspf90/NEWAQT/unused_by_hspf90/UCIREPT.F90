!

FUNCTION repext(Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Function and Dummy argument declarations
   !
   INTEGER :: repext
   INTEGER, INTENT(IN) :: Repid
   !
   ! Local variable declarations
   !
   INTEGER :: opid, optyp
   EXTERNAL getnxt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if a standard report exists
   !       1-exists, 0-does not exist

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     REPID - report id to check

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     does this report operation exist?
   opid = 0
   optyp = 11
   repext = 0
   Loop_1_1: DO
      CALL getnxt(optyp, opid)
      !         found the report we're looking for
      IF (opid > 0 .AND. opid == Repid) repext = 1
      IF (opid <= 0 .OR. repext/=0) EXIT Loop_1_1
   END DO Loop_1_1

END FUNCTION repext


SUBROUTINE addrept(Messfl, Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Repid
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, confil, erec, i, i0, i1, i4, i8, icnt, idno, ifound, ifun, init, itmp, itype, &
         & j, k, key, kgrp, len, match, nbmp, ncons, nimp, nload, nper, nrch, nuimp, nuper, &
         & opid, optyp, retcod, sno, srec, tclu, tgrp
   INTEGER, DIMENSION(100) :: bmpid, impid, ipos, perid, rchid
   CHARACTER(20), DIMENSION(100) :: cbmp, cimp, cload, cper, crch, cuimp, cuper
   CHARACTER(4) :: ccons4, ctmp4
   CHARACTER(1), DIMENSION(80) :: cstr1
   CHARACTER(20), DIMENSION(50) :: ctemp
   CHARACTER(4), DIMENSION(50) :: ctstyp
   CHARACTER(64) :: fname
   CHARACTER(8) :: itmnam
   CHARACTER(12) :: tname
   CHARACTER(80) :: ucibf
   EXTERNAL addfil, addopb, addopn, asrti, carvar, cvarar, estadd, getnxt, getse, getuci, haopsq, &
         & hgetc, hgeti, intchr, preuci, putuci, repexso, repmlsc, repuci, rtschk, xtable
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a standard report

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     REPID  - report id to add

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i8 = 8

   !     does this report operation exist?
   opid = 0
   optyp = 11
   ifound = 0
   Loop_1_5: DO
      CALL getnxt(optyp, opid)
      IF (opid > 0) THEN
         !         found a report
         !           found the report we're looking for
         IF (opid == Repid) ifound = 1
      END IF
      IF (opid <= 0 .OR. ifound/=0) THEN

         IF (ifound == 1) THEN
            !       we found this report and don't need to add it
            WRITE(99, *) "already have report ", Repid
         ELSE
            !       need to add this report, start collecting info
            WRITE(99, *) "adding report ", Repid

            !       number of reaches
            nrch = 0
            Loop_2_2: DO
               itmnam = "RCHID   "
               CALL hgeti(itmnam, i0, opid)
               IF (opid > 0) THEN
                  !           found a reach
                  nrch = nrch + 1
                  rchid(nrch) = opid
               END IF
               IF (opid == -99) THEN
                  IF (nrch > 0) THEN
                     !         sort the reaches
                     CALL asrti(i1, nrch, rchid, ipos)
                     !         get reach descriptions
                     DO i = 1, nrch
                        itmnam = "RCHDESC "
                        CALL hgetc(itmnam, rchid(i), crch(i))
                     END DO
                  END IF

                  !       number of BMPs
                  nbmp = 0
                  DO
                     itmnam = "BMPID   "
                     CALL hgeti(itmnam, i0, opid)
                     IF (opid > 0) THEN
                        !           found a BMP
                        nbmp = nbmp + 1
                        bmpid(nbmp) = opid
                     END IF
                     IF (opid == -99) THEN
                        IF (nbmp > 0) THEN
                           !         get bmp descriptions
                           DO i = 1, nbmp
                              itmnam = "BMPDESC "
                              CALL hgetc(itmnam, bmpid(i), cbmp(i))
                           END DO
                        END IF

                        !       number of perlnds
                        nper = 0
                        DO
                           itmnam = "PERID   "
                           CALL hgeti(itmnam, i0, opid)
                           IF (opid > 0) THEN
                              !           found a PER
                              nper = nper + 1
                              perid(nper) = opid
                           END IF
                           IF (opid == -99) THEN
                              IF (nper > 0) THEN
                                 !         get perlnd descriptions
                                 DO i = 1, nper
                                    itmnam = "PERDESC "
                                    CALL hgetc(itmnam, perid(i), cper(i))
                                 END DO
                              END IF
                              IF (nper > 1) THEN
                                 !         need unique names only
                                 !         first string is unique
                                 nuper = 1
                                 cuper(nuper) = cper(1)
                                 DO i = 2, nper
                                    !           look thru other strings
                                    match = 0
                                    DO j = 1, nuper
                                       !             look thru existing uniques
                                       !               not unique
                                       IF (cper(i) == cuper(j)) match = 1
                                    END DO
                                    IF (match == 0) THEN
                                       !             unique perlnd
                                       nuper = nuper + 1
                                       cuper(nuper) = cper(i)
                                    END IF
                                 END DO
                              END IF

                              !       number of implnds
                              nimp = 0
                              DO
                                 itmnam = "IMPID   "
                                 CALL hgeti(itmnam, i0, opid)
                                 IF (opid > 0) THEN
                                    !           found a IMP
                                    nimp = nimp + 1
                                    impid(nimp) = opid
                                 END IF
                                 IF (opid == -99) THEN
                                    IF (nimp > 0) THEN
                                       !         get implnd descriptions
                                       DO i = 1, nimp
                                          itmnam = "IMPDESC "
                                          CALL hgetc(itmnam, impid(i), cimp(i))
                                       END DO
                                    END IF
                                    IF (nimp > 1) THEN
                                       !         need unique names only
                                       !         first string is unique
                                       nuimp = 1
                                       cuimp(nuimp) = cimp(1)
                                       DO i = 2, nimp
                                          !           look thru other strings
                                          match = 0
                                          DO j = 1, nuimp
                                             !             look thru existing uniques
                                             !               not unique
                                             IF (cimp(i) == cuimp(j)) match = 1
                                          END DO
                                          IF (match == 0) THEN
                                             !             unique implnd
                                             nuimp = nuimp + 1
                                             cuimp(nuimp) = cimp(i)
                                          END IF
                                       END DO
                                    END IF

                                    !       number of point loads
                                    nload = 0
                                    blkid = 5
                                    CALL getse(blkid, i1, srec, erec)
                                    IF (srec/=0) THEN
                                       !         external sources block exists
                                       key = srec
                                       CALL getuci(i0, key, ucibf)
                                       IF (key/=erec) THEN
                                          !           some records exist
                                          itmp = 0
                                          Loop_6_1: DO
                                             !             look for this rchres id
                                             IF (ucibf(1:3) == "WDM" .AND. ucibf(44:49) == &
                                                   "RCHRES" .AND. &
                                                   & ucibf(59:64) == "INFLOW") THEN
                                                !               this looks like a point load
                                                !               if range of operations here expand
                                                CALL rtschk(key, ucibf)
                                                READ(ucibf, 99003) idno
                                                99003 FORMAT(49X, i4, 27X)
                                                IF (idno/=itmp) THEN
                                                   !                 this appears to be a point load
                                                   ! for a different reach
                                                   CALL intchr(idno, i4, i1, k, cstr1(1))
                                                   CALL carvar(i4, cstr1, i4, ctmp4)
                                                   nload = nload + 1
                                                   cload(nload) = "Pt Load to Rch " // ctmp4
                                                   itmp = idno
                                                END IF
                                             END IF
                                             !             get next record
                                             CALL getuci(i0, key, ucibf)
                                             IF (key == erec) EXIT Loop_6_1
                                          END DO Loop_6_1
                                       END IF
                                    END IF

                                    !       read default cons
                                    ncons = 13
                                    ctemp(1) = "SEDIMENT(TONS)      "
                                    ctemp(2) = "NO3(LBS)            "
                                    ctemp(3) = "NH3(LBS)            "
                                    ctemp(4) = "NO2(LBS)            "
                                    ctemp(5) = "NO23(LBS)           "
                                    ctemp(6) = "ORGANIC N(LBS)      "
                                    ctemp(7) = "TOTAL N(LBS)        "
                                    ctemp(8) = "PO4(LBS)            "
                                    ctemp(9) = "ORGP(LBS)           "
                                    ctemp(10) = "TOTP(LBS)           "
                                    ctemp(11) = "FECAL COLI(#M ORGS) "
                                    ctemp(12) = "DO(LBS)             "
                                    ctemp(13) = "BOD(LBS)            "
                                    ctstyp(1) = "TSS "
                                    ctstyp(2) = "    "
                                    ctstyp(3) = "NH3 "
                                    ctstyp(4) = "    "
                                    ctstyp(5) = "    "
                                    ctstyp(6) = "    "
                                    ctstyp(7) = "    "
                                    ctstyp(8) = "PHOS"
                                    ctstyp(9) = "    "
                                    ctstyp(10) = "PHOS"
                                    ctstyp(11) = "FECA"
                                    ctstyp(12) = "DO  "
                                    ctstyp(13) = "BOD5"

                                    !       try to open cons file
                                    confil = 91
                                    OPEN(UNIT = confil, FILE="repcon.inp", STATUS="OLD", ERR=10)
                                    READ(confil, 99001) ncons
                                    DO j = 1, ncons
                                       !         read each line of cons file
                                       READ(confil, 99002) ctstyp(j), ctemp(j)
                                       99002 FORMAT(a4, 6X, a20)
                                    END DO
                                    CLOSE(UNIT = confil)
                                    EXIT Loop_2_2
                                 END IF
                              END DO
                           END IF
                        END DO
                     END IF
                  END DO
               END IF
            END DO Loop_2_2
            !       continue here if file does not exist

            !       finished collecting info

            !       add this new report to opn seq block
            10 blkid = 3
            !       find starting and ending records for this block
            CALL getse(blkid, i1, srec, erec)
            IF (srec/=0) THEN
               !         this block exists
               CALL preuci(erec)
               key = srec
               CALL getuci(i0, key, ucibf)
               CALL getuci(i0, key, ucibf)
               ifound = 0
               Loop_2_3: DO
                  !             found a rchres
                  IF (ucibf(7:12) == "RCHRES") ifound = key
                  !           get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == erec) THEN
                     IF (ifound > 0) THEN
                        !           add report operation to operation seq block
                        ucibf = "      REPORT            "
                        len = 80
                        CALL cvarar(len, ucibf, len, cstr1)
                        CALL intchr(Repid, i8, i0, i, cstr1(13))
                        CALL carvar(len, cstr1, len, ucibf)
                        CALL putuci(ucibf, i1, ifound)
                        CALL addopn(optyp, Repid)
                     END IF
                     EXIT Loop_2_3
                  END IF
               END DO Loop_2_3
            END IF

            !       does the report block exist yet?
            itype = (1000 * optyp) + 1
            CALL getse(itype, i1, srec, erec)
            IF (srec <= 0) THEN
               !         this block already exists
               !         need to add report block
               idno = 100
               tname = "REPORT"
               srec = 0
               erec = 0
               CALL addopb(idno, tname, srec, erec)
               !         report block has been added
            END IF

            !       add report tables if necessary
            DO i = 1, 5
               !         go through each of the 5 report tables
               tclu = 131
               ifound = 0
               !         check that this table exists
               idno = (optyp * 1000) + i
               CALL getse(idno, i1, srec, erec)
               IF (srec == 0) THEN
                  !           this table does not exist, add it
                  tgrp = 100 + i
                  kgrp = i
                  CALL estadd(Messfl, tclu, tgrp, kgrp, optyp, i1, srec, erec)
                  key = srec
                  CALL getuci(i0, key, ucibf)
                  ifound = key
               ELSE
                  !           this table already exists
                  !           check to see if this record is already in table
                  init = 1
                  Loop_3_4: DO
                     CALL xtable(Messfl, tclu, i, i1, init, i0, i1, key, ucibf, retcod)
                     IF (retcod == 2) THEN
                        READ(ucibf, 99001) sno
                        IF (Repid == sno) THEN
                           !                 this record is in the table already
                           retcod = 10
                           ifound = 1
                        END IF
                     END IF
                     init = 0
                     IF (retcod == 10) THEN
                        IF (ifound == 0) THEN
                           key = erec
                           CALL preuci(key)
                        END IF
                        EXIT Loop_3_4
                     END IF
                  END DO Loop_3_4
               END IF

               IF (ifound/=1) THEN
                  !           table already existed with this record, do nothing
                  !           need to build this record

                  IF (i == 1) THEN
                     !             flags table
                     !             build record
                     IF (Repid >= 1 .AND. Repid <= 3) THEN
                        icnt = nuper + nuimp
                     ELSE IF (Repid == 4 .OR. Repid == 5) THEN
                        icnt = nrch
                     ELSE IF (Repid == 6) THEN
                        icnt = nload
                     ELSE
                        icnt = nbmp
                     END IF
                     CALL intchr(icnt, i4, i0, k, cstr1(1))
                     CALL carvar(i4, cstr1, i4, ctmp4)
                     CALL intchr(ncons, i4, i0, k, cstr1(1))
                     CALL carvar(i4, cstr1, i4, ccons4)
                     IF (Repid == 1) THEN
                        ucibf = "    1        91 " // ccons4 // " " // ctmp4 // &
                              &"    0   16 1000 1000    5   12"
                        fname = "totlrept.out"
                     ELSE IF (Repid == 2) THEN
                        ucibf = "    2        92 " // ccons4 // " " // ctmp4 // &
                              &"    0   16 1000 1000    5   12"
                        fname = "pcntrept.out"
                     ELSE IF (Repid == 3) THEN
                        ucibf = "    3        93 " // ccons4 // " " // ctmp4 // &
                              &"    0   16 1000 1000    5   12"
                        fname = "unitrept.out"
                     ELSE IF (Repid == 4) THEN
                        ucibf = "    4        94 " // ccons4 // " " // ctmp4 // &
                              &"    0   20 1000 1000    5   12"
                        fname = "ryldrept.out"
                     ELSE IF (Repid == 5) THEN
                        ucibf = "    5        95 " // ccons4 // " " // ctmp4 // &
                              &"    0   20 1000 1000    5   12"
                        fname = "rdltrept.out"
                     ELSE IF (Repid == 6) THEN
                        ucibf = "    6        96 " // ccons4 // " " // ctmp4 // &
                              &"    0   20 1000 1000    5   12"
                        fname = "pntlrept.out"
                     ELSE IF (Repid == 7) THEN
                        ucibf = "    7        97 " // ccons4 // " " // ctmp4 // &
                              &"    0   20 1000 1000    5   12"
                        fname = "bmprrept.out"
                     END IF
                     ifun = 90 + Repid
                     CALL addfil(fname, ifun)
                     IF (ifound == 0) THEN
                        !               table already existed, but this record did not, add it
                        CALL putuci(ucibf, i1, key)
                        CALL getuci(i1, key, ucibf)
                     ELSE IF (ifound > 1) THEN
                        !               just added this table with this key
                        CALL repuci(ifound, ucibf)
                     END IF

                  ELSE IF (i == 2) THEN
                     !             title table
                     IF (Repid == 1) THEN
                        ucibf = "    1     Land Surface total-loads       "
                     ELSE IF (Repid == 2) THEN
                        ucibf = "    2     Land Surface percent loads     "
                     ELSE IF (Repid == 3) THEN
                        ucibf = "    3     Land Surface unit loads        "
                     ELSE IF (Repid == 4) THEN
                        ucibf = "    4     Reach total loads              "
                     ELSE IF (Repid == 5) THEN
                        ucibf = "    5     Reach total change(+gain,-loss)"
                     ELSE IF (Repid == 6) THEN
                        ucibf = "    6     Point Loads                    "
                     ELSE IF (Repid == 7) THEN
                        ucibf = "    7     BMP Removals                   "
                     END IF
                     IF (ifound == 0) THEN
                        !               table already existed, but this record did not, add it
                        CALL putuci(ucibf, i1, key)
                        CALL getuci(i1, key, ucibf)
                     ELSE IF (ifound > 1) THEN
                        !               just added this table with this key
                        CALL repuci(ifound, ucibf)
                     END IF

                  ELSE IF (i == 3) THEN
                     !             src table
                     ucibf = " "
                     IF (Repid >= 1 .AND. Repid <= 3) THEN
                        DO j = 1, nuper
                           WRITE(ucibf, 99005) Repid, cuper(j)
                           IF (j == 1 .AND. ifound > 1) THEN
                              CALL repuci(ifound, ucibf)
                              ifound = 0
                           ELSE
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i1, key, ucibf)
                           END IF
                        END DO
                        DO j = 1, nuimp
                           WRITE(ucibf, 99005) Repid, cuimp(j)
                           IF (j == 1 .AND. ifound > 1) THEN
                              CALL repuci(ifound, ucibf)
                              ifound = 0
                           ELSE
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i1, key, ucibf)
                           END IF
                        END DO
                     ELSE IF (Repid == 4 .OR. Repid == 5) THEN
                        DO j = 1, nrch
                           WRITE(ucibf, 99005) Repid, crch(j)
                           IF (j == 1 .AND. ifound > 1) THEN
                              CALL repuci(ifound, ucibf)
                              ifound = 0
                           ELSE
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i1, key, ucibf)
                           END IF
                        END DO
                     ELSE IF (Repid == 6) THEN
                        DO j = 1, nload
                           WRITE(ucibf, 99005) Repid, cload(j)
                           IF (j == 1 .AND. ifound > 1) THEN
                              CALL repuci(ifound, ucibf)
                              ifound = 0
                           ELSE
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i1, key, ucibf)
                           END IF
                        END DO
                     ELSE IF (Repid == 7) THEN
                        DO j = 1, nbmp
                           WRITE(ucibf, 99005) Repid, cbmp(j)
                           IF (j == 1 .AND. ifound > 1) THEN
                              CALL repuci(ifound, ucibf)
                              ifound = 0
                           ELSE
                              CALL putuci(ucibf, i1, key)
                              CALL getuci(i1, key, ucibf)
                           END IF
                        END DO
                     END IF

                  ELSE IF (i == 4) THEN
                     !             con table
                     DO j = 1, ncons
                        WRITE(ucibf, 99004) Repid, ctemp(j)

                        !     + + + OUTPUT FORMATS + + +
                        99004 FORMAT(i5, 5X, a20, " SUM     5    3")
                        IF (ifound == 0) THEN
                           !                 table already existed, but this record did not, add it
                           CALL putuci(ucibf, i1, key)
                           CALL getuci(i1, key, ucibf)
                        ELSE IF (ifound > 1) THEN
                           !                 just added this table with this key
                           CALL repuci(ifound, ucibf)
                           ifound = 0
                        END IF
                     END DO

                  ELSE IF (i == 5) THEN
                     !             summ table
                     IF (Repid == 1) THEN
                        ucibf = "    1           Total Load     SUM  Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 2) THEN
                        ucibf = "    2             Pct Load     PCT  Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 3) THEN
                        ucibf = "    3            Unit Load     AVER Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 4) THEN
                        ucibf = "    4                          SUM  Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 5) THEN
                        ucibf = "    5          Total Delta     AVER Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 6) THEN
                        ucibf = "    6                          AVER Average" // &
                              &"              AVER    1"
                     ELSE IF (Repid == 7) THEN
                        ucibf = "    7                          AVER Average" // &
                              &"              AVER    1"
                     END IF
                     IF (ifound == 0) THEN
                        !               table already existed, but this record did not, add it
                        CALL putuci(ucibf, i1, key)
                        CALL getuci(i1, key, ucibf)
                     ELSE IF (ifound > 1) THEN
                        !               just added this table with this key
                        CALL repuci(ifound, ucibf)
                     END IF
                  END IF

               END IF
            END DO

            IF (ifound/=1) THEN
               IF (Repid/=6) THEN
                  !           now call routine to add appropriate mass-link/schematics
                  CALL repmlsc(Repid, nrch, rchid, nbmp, bmpid, nuper, cuper, nuimp, cuimp, nper, &
                        & perid, cper, nimp, impid, cimp)
               ELSE
                  !           need to add external sources for point loads
                  CALL repexso(ncons, ctstyp)
               END IF
            END IF

         END IF
         EXIT Loop_1_5
      END IF
   END DO Loop_1_5

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i5, 75X)
   99005 FORMAT(i5, 5X, a20)

END SUBROUTINE addrept


SUBROUTINE delrept(Repid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Repid
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, i, i0, i8, ifun, len, optyp
   CHARACTER(20) :: cstr
   CHARACTER(1), DIMENSION(20) :: cstr1
   CHARACTER(8) :: itmnam
   EXTERNAL cvarar, delfil, delopn, hdel, hdelop, hgeti, intchr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a standard report

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     REPID - report id to delete

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i8 = 8

   optyp = 11
   cstr = "REPORT              "
   len = 14
   CALL cvarar(len, cstr, len, cstr1)
   CALL intchr(Repid, i8, i0, i, cstr1(7))
   blkid = 3
   CALL hdel(blkid, len, cstr1)
   !     find associated file unit number
   itmnam = "REPUNIT "
   CALL hgeti(itmnam, Repid, ifun)
   !     delete this file from files block
   CALL delfil(ifun)

   CALL hdelop(optyp, Repid)

END SUBROUTINE delrept


SUBROUTINE delallr
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: ifun, opid, optyp
   CHARACTER(8) :: itmnam
   EXTERNAL delfil, getnxt, hdelop, hgeti
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete all reports

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     do any report operations exist?
   opid = 0
   optyp = 11
   Loop_1_1: DO
      CALL getnxt(optyp, opid)
      IF (opid > 0) THEN
         !         found a report
         !         find associated file unit number
         itmnam = "REPUNIT "
         CALL hgeti(itmnam, opid, ifun)
         !         delete this file from files block
         CALL delfil(ifun)
         !         delete report
         CALL hdelop(optyp, opid)
      END IF
      IF (opid <= 0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE delallr


SUBROUTINE repmlsc(Repid, Nrch, Rchid, Nbmp, Bmpid, Nuper, Cuper, Nuimp, Cuimp, Nper, Perid, Cper, &
      & Nimp, Impid, Cimp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nrch
   INTEGER, INTENT(IN) :: Nbmp
   INTEGER, INTENT(IN) :: Nuper
   INTEGER, INTENT(IN) :: Nuimp
   INTEGER, INTENT(IN) :: Nper
   INTEGER, INTENT(IN) :: Nimp
   INTEGER :: Repid
   INTEGER, DIMENSION(Nrch) :: Rchid
   INTEGER, DIMENSION(Nbmp) :: Bmpid
   CHARACTER(20), INTENT(IN), DIMENSION(Nuper) :: Cuper
   CHARACTER(20), INTENT(IN), DIMENSION(Nuimp) :: Cuimp
   INTEGER, DIMENSION(Nper) :: Perid
   CHARACTER(20), INTENT(IN), DIMENSION(Nper) :: Cper
   INTEGER, DIMENSION(Nimp) :: Impid
   CHARACTER(20), INTENT(IN), DIMENSION(Nimp) :: Cimp
   !
   ! Local variable declarations
   !
   INTEGER :: acnt, blkid, erec, i, i0, i1, i10, i11, i4, i5, i6, i7, idkey, itemp, j, k, key, l, &
         & mlno, srec
   CHARACTER(4) :: cstr
   CHARACTER(1), DIMENSION(10) :: cstr1
   CHARACTER(10) :: cstr10
   REAL, DIMENSION(50) :: rarea
   REAL :: sum, tarea
   INTEGER, DIMENSION(50) :: tpid
   CHARACTER(80) :: ucibf
   EXTERNAL carvar, decchr, getml, getse, getuci, intchr, preuci, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add appropriate mass-link and schematics for a standard report

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     REPID - report id to add
   !     NRCH  - number of reaches
   !     RCHID - array of reach ids
   !     NBMP  - number of bmps
   !     BMPID - array of bmp ids
   !     NUPER - number of unique perlnds
   !     CUPER - unique perlnd descriptions
   !     NUIMP - number of unique implnds
   !     CUIMP - unique implnd descriptions
   !     NPER  - number of perlnds
   !     PERID - array of perlnd ids
   !     CPER  - array of perlnd descriptions
   !     NIMP  - number of implnds
   !     IMPID - array of implnd ids
   !     CIMP  - array of implnd descriptions

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +
   99002 FORMAT(49X, i4, 27X)

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i4 = 4
   i5 = 5
   i6 = 6
   i7 = 7
   i10 = 10
   i11 = 11

   !     get starting and ending keys
   blkid = 10
   CALL getse(blkid, i1, srec, erec)

   IF (srec/=0) THEN
      !       this table exists

      IF (Repid == 1 .OR. Repid == 2) THEN
         idkey = srec
         CALL getuci(i0, idkey, ucibf)
         Loop_1_1: DO
            !           look for this reach or bmprac
            IF ((ucibf(1:6) == "PERLND") .AND. (ucibf(44:49) == "BMPRAC" .OR. ucibf(44:49) == &
                  "RCHRES") &
                  & ) THEN
               !             we need a copy of this record going to this report
               !             look for perlnd to report mass link
               CALL getml(i4, mlno)
               ucibf(44:49) = "REPORT"
               CALL intchr(Repid, i4, i0, i, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(50:53) = cstr(1:4)
               CALL intchr(mlno, i4, i0, i, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(57:60) = cstr(1:4)
               !             figure out source id
               READ(ucibf, 99001) itemp
               k = 0
               DO i = 1, Nper
                  IF (Perid(i) == itemp) THEN
                     DO j = 1, Nuper
                        IF (Cper(i) == Cuper(j)) k = j
                     END DO
                  END IF
               END DO
               CALL intchr(k, i4, i0, l, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(72:75) = cstr(1:4)
               CALL putuci(ucibf, i1, idkey)
            ELSE IF ((ucibf(1:6) == "IMPLND") .AND. &
                     &(ucibf(44:49) == "BMPRAC" .OR. ucibf(44:49) == "RCHRES")) THEN
               CALL getml(i5, mlno)
               ucibf(44:49) = "REPORT"
               CALL intchr(Repid, i4, i0, i, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(50:53) = cstr(1:4)
               CALL intchr(mlno, i4, i0, i, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(57:60) = cstr(1:4)
               !             figure out source id
               READ(ucibf, 99001) itemp
               k = 0
               DO i = 1, Nimp
                  IF (Impid(i) == itemp) THEN
                     DO j = 1, Nuimp
                        IF (Cimp(i) == Cuimp(j)) k = j + Nuper
                     END DO
                  END IF
               END DO
               CALL intchr(k, i4, i0, l, cstr1(1))
               CALL carvar(i4, cstr1, i4, cstr)
               ucibf(72:75) = cstr(1:4)
               CALL putuci(ucibf, i1, idkey)
            END IF
            !             get next record
            IF (idkey/=erec) CALL getuci(i0, idkey, ucibf)
            IF (idkey == erec) EXIT Loop_1_1
         END DO Loop_1_1
      ELSE IF (Repid == 3) THEN
         !         add report 3 schematic for perlnds
         idkey = erec
         CALL preuci(idkey)
         CALL getml(i4, mlno)
         DO i = 1, Nuper
            !           look for each unique perlnd name
            acnt = 0
            DO j = 1, Nper
               IF (Cper(j) == Cuper(i)) THEN
                  !               find records with areas
                  key = srec
                  CALL getuci(i0, key, ucibf)
                  Loop_3_2: DO
                     !                 look for this reach or bmprac
                     CALL intchr(Perid(j), i4, i0, k, cstr1(1))
                     CALL carvar(i4, cstr1, i4, cstr)
                     IF ((ucibf(1:6) == "PERLND" .AND. ucibf(7:10) == cstr(1:4)) .AND. &
                           & (ucibf(44:49) == "BMPRAC" .OR. ucibf(44:49) == "RCHRES")) THEN
                        !                   we need to know this area
                        acnt = acnt + 1
                        READ(ucibf, 99003) rarea(acnt)
                        tpid(acnt) = Perid(j)
                     END IF
                     !                   get next record
                     IF (key/=erec) CALL getuci(i0, key, ucibf)
                     IF (key == erec) EXIT Loop_3_2
                  END DO Loop_3_2
               END IF
            END DO
            IF (acnt > 0) THEN
               !             sum the areas for this perlnd name
               sum = 0.0
               DO k = 1, acnt
                  sum = sum + rarea(k)
               END DO
               !             build the new records
               ucibf = "PERLND                       " // "              REPORT   3"
               DO k = 1, acnt
                  CALL intchr(tpid(k), i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(7:10) = cstr(1:4)
                  tarea = rarea(k) / sum
                  CALL decchr(tarea, i10, i0, l, cstr1(1))
                  CALL carvar(i10, cstr1, i10, cstr10)
                  ucibf(29:38) = cstr10(1:10)
                  CALL intchr(mlno, i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(57:60) = cstr(1:4)
                  CALL intchr(i, i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(72:75) = cstr(1:4)
                  CALL putuci(ucibf, i1, idkey)
               END DO
            END IF
         END DO
         !         add report 3 schematic for implnds
         idkey = erec
         CALL preuci(idkey)
         CALL getml(i5, mlno)
         DO i = 1, Nuimp
            !           look for each unique implnd name
            acnt = 0
            DO j = 1, Nimp
               IF (Cimp(j) == Cuimp(i)) THEN
                  !               find records with areas
                  key = srec
                  CALL getuci(i0, key, ucibf)
                  Loop_3_3: DO
                     !                 look for this reach or bmprac
                     CALL intchr(Impid(j), i4, i0, k, cstr1(1))
                     CALL carvar(i4, cstr1, i4, cstr)
                     IF ((ucibf(1:6) == "IMPLND" .AND. ucibf(7:10) == cstr(1:4)) .AND. &
                           & (ucibf(44:49) == "BMPRAC" .OR. ucibf(44:49) == "RCHRES")) THEN
                        !                   we need to know this area
                        acnt = acnt + 1
                        READ(ucibf, 99003) rarea(acnt)
                        tpid(acnt) = Impid(j)
                     END IF
                     !                   get next record
                     IF (key/=erec) CALL getuci(i0, key, ucibf)
                     IF (key == erec) EXIT Loop_3_3
                  END DO Loop_3_3
               END IF
            END DO
            IF (acnt > 0) THEN
               !             sum the areas for this implnd name
               sum = 0.0
               DO k = 1, acnt
                  sum = sum + rarea(k)
               END DO
               !             build the new records
               ucibf = "IMPLND                       " // "              REPORT   3"
               DO k = 1, acnt
                  CALL intchr(tpid(k), i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(7:10) = cstr(1:4)
                  tarea = rarea(k) / sum
                  CALL decchr(tarea, i10, i0, l, cstr1(1))
                  CALL carvar(i10, cstr1, i10, cstr10)
                  ucibf(29:38) = cstr10(1:10)
                  CALL intchr(mlno, i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(57:60) = cstr(1:4)
                  itemp = i + Nuper
                  CALL intchr(itemp, i4, i0, l, cstr1(1))
                  CALL carvar(i4, cstr1, i4, cstr)
                  ucibf(72:75) = cstr(1:4)
                  CALL putuci(ucibf, i1, idkey)
               END DO
            END IF
         END DO
      ELSE IF (Repid == 4 .OR. Repid == 5) THEN
         !         standard reports 4 or 5
         idkey = erec
         CALL preuci(idkey)
         IF (Repid == 4) THEN
            CALL getml(i6, mlno)
         ELSE
            CALL getml(i11, mlno)
         END IF
         ucibf = "RCHRES                              1.     REPORT"
         DO i = 1, Nrch
            CALL intchr(Rchid(i), i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(7:10) = cstr(1:4)
            CALL intchr(Repid, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(50:53) = cstr(1:4)
            CALL intchr(mlno, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(57:60) = cstr(1:4)
            CALL intchr(i, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(72:75) = cstr(1:4)
            CALL putuci(ucibf, i1, idkey)
         END DO
      ELSE IF (Repid == 7) THEN
         idkey = erec
         CALL preuci(idkey)
         CALL getml(i7, mlno)
         ucibf = "BMPRAC                              1.     REPORT"
         DO i = 1, Nbmp
            CALL intchr(Bmpid(i), i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(7:10) = cstr(1:4)
            CALL intchr(Repid, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(50:53) = cstr(1:4)
            CALL intchr(mlno, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(57:60) = cstr(1:4)
            itemp = Nbmp - i + 1
            CALL intchr(itemp, i4, i0, j, cstr1(1))
            CALL carvar(i4, cstr1, i4, cstr)
            ucibf(72:75) = cstr(1:4)
            CALL putuci(ucibf, i1, idkey)
         END DO
      END IF
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(6X, i4, 60X)
   99003 FORMAT(28X, f10.3, 42X)

END SUBROUTINE repmlsc


SUBROUTINE repexso(Ncons, Ctstyp)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ncons
   CHARACTER(4), INTENT(IN), DIMENSION(Ncons) :: Ctstyp
   !
   ! Local variable declarations
   !
   INTEGER :: blkid, erec, i, i0, i1, i2, k, key, srec
   CHARACTER(1), DIMENSION(2) :: cstr1
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, intchr, putuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add appropriate ext src entries for point loads

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NCONS - number of constituents
   !     CTSTYP- array constituent time series types

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(6X, i4, 60X)
   99002 FORMAT(49X, i4, 27X)
   99003 FORMAT(28X, f10.3, 42X)

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2

   blkid = 5
   CALL getse(blkid, i1, srec, erec)
   IF (srec/=0) THEN
      !       external sources block exists
      DO i = 1, Ncons
         !         look for an external source of each constituent
         IF (Ctstyp(i)/="    ") THEN
            key = srec
            CALL getuci(i0, key, ucibf)
            IF (key/=erec) THEN
               Loop_2_1: DO
                  !             some records exist
                  !               look for this rchres id
                  IF (ucibf(1:3) == "WDM" .AND. ucibf(44:49) == "RCHRES" .AND. ucibf(59:64) &
                        & == "INFLOW" .AND. ucibf(12:15) == Ctstyp(i)) THEN
                     !                 this looks like a point load
                     ucibf(44:71) = "REPORT   6     INPUT  TIMSER"
                     CALL intchr(i, i2, i0, k, cstr1(1))
                     ucibf(72:72) = cstr1(1)
                     ucibf(73:73) = cstr1(2)
                     CALL putuci(ucibf, i1, key)
                  END IF
                  !               get next record
                  CALL getuci(i0, key, ucibf)
                  IF (key == erec) EXIT Loop_2_1
               END DO Loop_2_1
            END IF
         END IF
      END DO
   END IF

END SUBROUTINE repexso
