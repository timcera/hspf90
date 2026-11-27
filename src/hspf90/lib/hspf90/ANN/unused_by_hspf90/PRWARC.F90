!

SUBROUTINE prwarc(Messfl, Wdmsfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   !
   ! Local variable declarations
   !
   INTEGER :: resp, sclu, sgrp
   EXTERNAL prwmex, prwmim, qresp, wdmdmp
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Import to, export from, or dump WDM file.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     WDMSFL - Fortran unit number for WDM file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   sclu = 30

   !       do archive menu
   100 sgrp = 1
   CALL qresp(Messfl, sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         export datasets
      CALL prwmex(Messfl, Wdmsfl, sclu)
      GOTO 200
   CASE (3)

      !         dump WDM records
      CALL wdmdmp(Messfl, Wdmsfl, sclu)

      !         back to opening screen
      GOTO 200
   CASE (4)
      GOTO 200
   END SELECT

   !         import datasets
   CALL prwmim(Messfl, Wdmsfl, sclu)

   200 IF (resp/=4) GOTO 100

END SUBROUTINE prwarc


SUBROUTINE prwmim(Messfl, Wdmsfl, Sclu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(160) :: buff
   CHARACTER(1), DIMENSION(3), SAVE :: cclu
   CHARACTER(1), DIMENSION(3) :: ccom, cdat, cdsn, cend, clab, cpoi
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd
   CHARACTER(1), DIMENSION(40) :: ctype
   INTEGER :: donfg, drec, dsn, dstype, i, iret, j, k, ndn, ndp, nsa, nsp, nup, psa, retcod, &
         & saind, salen, satyp, sgrp, skipfg, sucifl
   INTEGER, SAVE :: i0, i1, i10, i3, i4, i40, i6, i80
   INTEGER, DIMENSION(10) :: ival
   REAL, DIMENSION(10) :: rval
   EXTERNAL chrchr, gettxt, pmxcnw, pmxtxi, pmxtxt, prntxt, prwmai, prwmdi, prwmsi, prwmti, &
         & prwmxi, qfclos, qfopen, qresp, qrespi, wdbsac, wdbsai, wdbsar, wdbsgx, wddsck, wddsdl, &
         & wdlbax, zbldwr, zgtret, zmnsst, zstcma
   !
   ! End of declarations
   !

   !     inport WDM dataset from sequential file to WDMSFL

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster number on message file

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i3, i4, i6, i10, i40, i80/0, 1, 3, 4, 6, 10, 40, 80/
   DATA cclu/"C", "L", "U"/

   !     + + + END SPECIFICATIONS + + +

   !     open import file
   sgrp = 11
   CALL qfopen(Messfl, Sclu, sgrp, sucifl, retcod)

   IF (retcod == 0) THEN
      !       make interrupt available
      i = 16
      CALL zstcma(i, i1)
      !       get needed block headings from messfl
      i = i80
      sgrp = 12
      CALL gettxt(Messfl, Sclu, sgrp, i, buff)
      CALL chrchr(i3, buff(1), cdsn)
      CALL chrchr(i3, buff(5), cend)
      CALL chrchr(i3, buff(9), ccom)
      CALL chrchr(i3, buff(13), clab)
      CALL chrchr(i3, buff(17), cpoi)
      CALL chrchr(i3, buff(21), cdat)
      CALL chrchr(i3, buff(13), clab)
      !       get text dataset types
      i = i40
      sgrp = 13
      CALL gettxt(Messfl, Sclu, sgrp, i, ctype)

      sgrp = 14
      CALL pmxcnw(Messfl, Sclu, sgrp, i1, i1, -i1, j)

      !       loop to write out general comments
      donfg = 0
      Loop_1_1: DO
         READ(sucifl, 99001)(buff(i), i = 1, i80)
         IF (strfnd(i4, buff, i3, cdsn) == 0 .AND. strfnd(i4, buff, i3, cclu) == 0) THEN
            !           general comment line, write it to terminal
            i = lenstr(i80 - 2, buff)
            CALL zbldwr(i, buff, i0, -i1, j)
         ELSE
            donfg = 1
         END IF
         IF (donfg/=0) THEN
            !       blank line to hold screen
            buff(1) = " "
            CALL zbldwr(i1, buff, i0, i0, j)
            !         interrupt user wants out
            IF (j == 7) retcod = 1
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   IF (retcod == 0) THEN
      !         process a dsn
      50 dsn = chrint(i6, buff(11))
      IF (dsn > 0) THEN
         !           record contains dataset number
         j = strfnd(i40, ctype, i4, buff(27))
         dstype = 1 + ((j - 1) / 4)
         ndn = chrint(i3, buff(38))
         !             default
         IF (ndn == 0) ndn = 10
         nup = chrint(i3, buff(48))
         !             default
         IF (nup == 0) nup = 20
         nsa = chrint(i3, buff(58))
         !             default
         IF (nsa == 0) nsa = 20
         nsp = chrint(i3, buff(68))
         !             default
         IF (nsp == 0) nsp = 50
         ndp = chrint(i3, buff(78))
         !             default
         IF (ndp == 0) ndp = 100

         sgrp = 15
         CALL pmxtxi(Messfl, Sclu, sgrp, i3, i1, i1, i1, [dsn])
         Loop_1_4: DO

            !           loop to find valid dsn to write or skip
            skipfg = 0
            CALL wddsck(Wdmsfl, dsn, drec, iret)
            IF (iret == 0) THEN
               !               dsn exists, change, skip, or add data?
               sgrp = 15
               CALL pmxtxi(Messfl, Sclu, sgrp, i3, i1, -i1, i1, [dsn])
               CALL zmnsst
               sgrp = 16
               CALL qresp(Messfl, Sclu, sgrp, skipfg)
               !               check exit code
               CALL zgtret(iret)
               !                 user wants out
               IF (iret == 7) skipfg = 5
               IF (skipfg == 1) THEN
                  !                 make prev available
                  i = 4
                  CALL zstcma(i, i1)
                  !                 change dsn to write
                  i = dsn
                  dsn = -999
                  sgrp = 17
                  CALL qrespi(Messfl, Sclu, sgrp, dsn)
                  !                 check exit code
                  CALL zgtret(iret)
                  IF (iret == 2) THEN
                     !                   user selected prev
                     dsn = i
                  ELSE IF (iret == 7) THEN
                     !                   user wants out
                     skipfg = 5
                  END IF
                  !                 turn off prev
                  i = 4
                  CALL zstcma(i, i0)
               ELSE IF (skipfg == 4) THEN
                  !                 overwrite, delete current dataset
                  CALL wddsdl(Wdmsfl, dsn, retcod)
                  skipfg = 0
               END IF
            END IF
            IF (skipfg/=1) THEN

               IF (skipfg == 0) THEN
                  !             copy label from import file to new dsn, first add label
                  CALL wdlbax(Wdmsfl, dsn, dstype, ndn, nup, nsa, nsp, ndp, psa)
                  Loop_2_2: DO
                     !             next attributes
                     READ(sucifl, 99001)(buff(i), i = 1, i80)
                     donfg = strfnd(i3, buff(3), i3, cdat)
                     IF (strfnd(i3, buff(3), i3, clab)/=0 .OR. donfg/=0) THEN

                        IF (donfg == 0) THEN
                           !               now in attributes
                           52 READ(sucifl, 99001)(buff(i), i = 1, i80)
                           !                 are we at end?
                           IF (strfnd(i3, buff(3), i3, cend) > 0) THEN
                              !                   yes, get out of this loop
                              donfg = 2
                              saind = 0
                           ELSE
                              !                   which attribute
                              CALL wdbsgx(Messfl, buff(5), saind, satyp, salen)
                           END IF
                           IF (saind > 0) THEN
                              !                   valid attribute type
                              SELECT CASE (satyp)
                              CASE (1)
                              CASE (2)

                                 !                     real attribute
                                 j = 1
                                 DO i = 1, salen
                                    j = j + 10
                                    IF (j > i80) THEN
                                       j = j + 10
                                       READ(sucifl, 99001)(buff(k), k = 81, 160)
                                    END IF
                                    rval(i) = chrdec(i10, buff(j))
                                 END DO
                                 CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, rval, retcod)
                                 GOTO 54
                              CASE (3)

                                 !                     character attribute
                                 IF ((salen + 12) > i80) READ(sucifl, 99001)(buff(k), k = 81, 148)
                                 CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, buff(13), retcod)
                                 GOTO 54
                              END SELECT

                              !                     integer attribute
                              j = 1
                              DO i = 1, salen
                                 j = j + 10
                                 IF (j > i80) THEN
                                    j = j + 10
                                    READ(sucifl, 99001)(buff(k), k = 81, 160)
                                 END IF
                                 ival(i) = chrint(i10, buff(j))
                              END DO
                              CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, ival, retcod)

                           ELSE IF (donfg == 0) THEN
                              !                   unknown attribute
                              retcod = 1
                           END IF

                           54 IF (retcod/=0) THEN
                              !                   problem writing out attributes
                              sgrp = 18
                              CALL pmxtxi(Messfl, Sclu, sgrp, i3, -i1, i0, i1, [retcod])
                              !                   check exit code
                              CALL zgtret(iret)
                              !                     user wants out
                              IF (iret == 7) skipfg = 5
                              !                   reset return code
                              retcod = 0
                           END IF
                           !                 look for more attributes
                           IF (donfg == 0 .AND. skipfg/=5) GOTO 52
                        ELSE
                           !               no attributes found to write on a new dataset, skip
                           sgrp = 19
                           CALL pmxtxt(Messfl, Sclu, sgrp, i3, -i1)
                           !               check exit code
                           CALL zgtret(iret)
                           IF (iret == 7) THEN
                              !                 user wants out
                              skipfg = 5
                           ELSE
                              !                 skip
                              skipfg = 2
                           END IF
                        END IF
                        EXIT Loop_2_2
                     END IF
                  END DO Loop_2_2

                  !             **** ADD POINTERS HERE SOMEDAY ****

               END IF

               IF (skipfg/=2 .AND. skipfg/=5) THEN
                  !             skip to data
                  donfg = 0
                  Loop_2_3: DO
                     READ(sucifl, 99001)(buff(i), i = 1, i80)
                     IF (strfnd(i3, buff, i3, cend) > 0) donfg = 1
                     IF (strfnd(i3, buff(3), i3, cdat)/=0 .OR. donfg/=0) THEN

                        IF (donfg == 0) THEN
                           !               data exists, now input it
                           SELECT CASE (dstype)
                           CASE (1)
                           CASE (2)

                              !                 table data
                              CALL prwmxi(Messfl, Wdmsfl, sucifl, dsn, retcod)
                              EXIT Loop_2_3
                           CASE (3)
                              GOTO 56
                           CASE (4)
                              GOTO 56
                           CASE (5)

                              !                 DLG data
                              CALL prwmdi(Wdmsfl, sucifl, dsn, retcod)
                              EXIT Loop_2_3
                           CASE (6)
                              GOTO 56
                           CASE (7)
                              GOTO 56
                           CASE (8)

                              !                 attribute datasets
                              CALL prwmai(Wdmsfl, sucifl, dsn, retcod)
                              EXIT Loop_2_3
                           CASE (9)

                              !                 message file data
                              CALL prwmsi(Wdmsfl, sucifl, dsn, retcod)
                              EXIT Loop_2_3
                           END SELECT

                           !                 timeseries data
                           CALL prwmti(Wdmsfl, sucifl, dsn, retcod)
                           EXIT Loop_2_3

                           56 sgrp = 20
                           CALL pmxtxi(Messfl, Sclu, sgrp, i3, -i1, i0, i1, [dstype])
                           !                 check exit code
                           CALL zgtret(iret)
                           !                   user wants out
                           IF (iret == 7) skipfg = 5

                        END IF
                        EXIT Loop_2_3
                     END IF
                  END DO Loop_2_3
               END IF
               EXIT Loop_1_4
            END IF
         END DO Loop_1_4
      END IF

      IF (skipfg/=5) THEN
         Loop_1_5: DO
            !           look for more dsns
            READ(sucifl, 99001, END=100)(buff(i), i = 1, i80)
            IF (strfnd(i4, buff, i3, cdsn)/=0 .OR. strfnd(i4, buff, i3, cclu)/=0) EXIT Loop_1_5
         END DO Loop_1_5
      END IF
      IF (skipfg/=5) GOTO 50
      !       turn off interrupt
      100 i = 16
      CALL zstcma(i, i0)
      !       close import file
      i = 0
      CALL qfclos(sucifl, i)
      IF (skipfg/=5) THEN
         !         end of file, all datasets copied
         sgrp = 21
         CALL prntxt(Messfl, Sclu, sgrp)
      ELSE
         !         import interrupted
         sgrp = 22
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
   ELSE
      !       turn off interrupt
      i = 16
      CALL zstcma(i, i0)
      !       couldnt open import file or user didnt like comments
      sgrp = 23
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

END SUBROUTINE prwmim


SUBROUTINE prwmex(Messfl, Wdmsfl, Sclu)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32, &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CFBUFF.INC'
   INCLUDE 'CDSN.INC'
   INCLUDE 'CDRLOC.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   !
   ! Local variable declarations
   !
   INTEGER :: atans, cnum, dind, dlen, donfg, drec, dsaind, dscoun, dsfrec, dsmxtp, dsn, dsnxt, &
         & dstype, dtans, exdtfg, expfg, gpflg, i, init, ipau, iret, ival, j, jw, k, l, l1, l2, &
         & len, pfdsn, psa, psaval, psind, resp, retc, retcod, salen, samax, satyp, sgrp, &
         & sucifl, wrtfg
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(80) :: buff, cdsn
   CHARACTER(1), DIMENSION(78, 5) :: cbuff
   CHARACTER(4) :: cdum
   CHARACTER(1), DIMENSION(52) :: cstr
   CHARACTER(1), DIMENSION(40) :: ctype
   INTEGER, DIMENSION(5, 3) :: cval
   REAL(KIND=REAL64) :: dval
   INTEGER, DIMENSION(6) :: exedat, exsdat, ledat, lsdat
   INTEGER, SAVE :: i0, i1, i10, i78, i80, just
   INTEGER, EXTERNAL :: lenstr, timchk, wdrcgo
   CHARACTER(8) :: pthnam
   REAL :: rval
   EXTERNAL chrchr, datesq, decchr, gettxt, intchr, pmxtxi, prntxt, prwmae, prwmde, prwmme, &
         & prwmse, prwmte, prwmxe, qfclos, qfopen, qrescz, qresp, qrespm, wdatcp, wddsck, wdsagy, &
         & wtfndt, zgtret, zipc, zipi, zstcma
   !
   ! End of declarations
   !

   !     export WDM dataset from WDMSFL to sequential file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number of ANNIE message file
   !     WDMSFL - Fortran unit number of WDM file
   !     SCLU   - cluster number on message file

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA i0, i1, i10, i78, i80, just/0, 1, 10, 78, 80, 0/
   DATA blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   dlen = 6
   exdtfg = 0
   !     export not performed yet
   expfg = 0
   !     init to export data and attributes (with pause)
   atans = 1
   dtans = 1
   ipau = 1
   !     init comment buffer
   i = 5 * i78
   CALL zipc(i, blnk, cbuff)
   !     default to archive all datasets
   DSnind = -1
   dsmxtp = 9
   dsnxt = 0
   dstype = 0
   !     init output file to 'not opened'
   sucifl = 0

   !       do main Eport menu
   100 sgrp = 31
   CALL qresp(Messfl, Sclu, sgrp, resp)

   SELECT CASE (resp)
   CASE (1)
   CASE (2)

      !         select datasets to export
      pthnam = "AE"
      CALL prwmse(Messfl, Wdmsfl, DSNBMX, pthnam, DSnbuf, DSncnt)
      IF (DSncnt > 0) THEN
         !           datasets selected, init index
         DSnind = 0
      ELSE
         !           no data sets selected, set to export all
         DSnind = -1
      END IF
      GOTO 200
   CASE (3)

      !         define whether or not to output attributes and data?
      cnum = 3
      cval(1, 1) = atans
      cval(2, 1) = dtans
      cval(3, 1) = ipau
      sgrp = 38
      CALL qrespm(Messfl, Sclu, sgrp, i1, i1, cnum, [ival], rval, cval, buff)
      atans = cval(1, 1)
      dtans = cval(2, 1)
      ipau = cval(3, 1)
      GOTO 200
   CASE (4)

      !         specify comments for export file
      cnum = 5
      sgrp = 33
      CALL qrescz(Messfl, Sclu, sgrp, i1, i1, i1, cnum, i1, i1, 5 * i78, ival, rval, dval, cval, &
            & cbuff)
      GOTO 200
   CASE (5)

      !         perform export
      IF (sucifl > 0) THEN
         !           ok to export, get headings from messfl
         i = 52
         sgrp = 35
         CALL gettxt(Messfl, Sclu, sgrp, i, cstr)
         !           write out general headings
         !           **** need to add date and names ****
         !           date
         WRITE(sucifl, 99002)(cstr(i), i = 9, 16)
         !           wdmsfl
         WRITE(sucifl, 99002)(cstr(i), i = 1, 8)
         !           system
         WRITE(sucifl, 99002)(cstr(i), i = 17, 24)
         !           comment
         WRITE(sucifl, 99002)(cstr(i), i = 25, 32)
         k = 0
         Loop_1_2: DO
            !             export any comment lines containing text
            k = k + 1
            i = lenstr(i78, cbuff(1, k))
            !               more comments
            IF (i > 0) WRITE(sucifl, 99002) blnk, blnk, (cbuff(j, k), j = 1, i)
            IF (k >= 5) THEN
               !           end comments
               WRITE(sucifl, 99002)(cstr(j), j = 49, 52), (cstr(i), i = 25, 32)

               !           get dsn types
               i = 40
               sgrp = 34
               CALL gettxt(Messfl, Sclu, sgrp, i, ctype)

               dscoun = 0

               !           make interrupt available
               i = 16
               CALL zstcma(i, i1)
               DO

                  !             write dsn loop
                  dscoun = dscoun + 1
                  !             next message should clear the screen
                  init = 1
                  !             keep going
                  IF (DSnind == -1) THEN
                     Loop_3_1: DO
                        !               get next dataset to archive from directory
                        IF (dsnxt == 0) THEN
                           !                   no datasets of current type, try next one
                           dstype = dstype + 1
                           IF (dstype <= dsmxtp) THEN
                              !                     get directory record
                              drec = 1
                              dind = wdrcgo(Wdmsfl, drec)
                              pfdsn = PTsnum + (dstype - 1) * 2 + 1
                              dsnxt = WIbuff(pfdsn, dind)
                           END IF
                        END IF
                        IF (dsnxt/=0 .OR. dstype >= dsmxtp) THEN

                           dsn = dsnxt

                           IF (dsn > 0) THEN
                              !                 get next dsn
                              CALL wddsck(Wdmsfl, dsn, drec, retc)
                              dind = wdrcgo(Wdmsfl, drec)
                              dsnxt = WIbuff(2, dind)
                           END IF
                           EXIT Loop_3_1
                        END IF
                     END DO Loop_3_1
                  ELSE
                     !               dsn from buffer
                     DSnind = DSnind + 1
                     IF (DSnind <= DSncnt) THEN
                        dsn = DSnbuf(DSnind)
                     ELSE
                        !                 all dsn written
                        dsn = 0
                     END IF
                  END IF

                  IF (dsn > 0) THEN
                     !               another dataset to export
                     CALL wddsck(Wdmsfl, dsn, dsfrec, retc)
                     IF (retc/=0) THEN
                        !                 dataset doesnt exist
                        sgrp = 36
                        CALL pmxtxi(Messfl, Sclu, sgrp, i10, init, i0, i1, [dsn])
                     ELSE
                        dind = wdrcgo(Wdmsfl, dsfrec)
                        !                 beginning message
                        sgrp = 39
                        CALL pmxtxi(Messfl, Sclu, sgrp, i10, init, i1, i1, [dsn])
                        !                 next text message should not clear screen
                        init = -1
                        !                 get template dsn record
                        i = 80
                        sgrp = 37
                        CALL gettxt(Messfl, Sclu, sgrp, i, cdsn)
                        !                 fill in dsn
                        len = 6
                        CALL intchr(dsn, len, just, j, cdsn(11))
                        !                 fill in type
                        dstype = WIbuff(6, dind)
                        IF (dstype == 9) THEN
                           !                   message data set, use CLU instead of DSN for header
                           cdsn(1) = "C"
                           cdsn(2) = "L"
                           cdsn(3) = "U"
                        END IF
                        i = 4
                        CALL chrchr(i, ctype((dstype * 4) - 3), cdsn(27))
                        !                 fill in ndn
                        k = WIbuff(9, dind) - WIbuff(8, dind) - 1
                        len = 3
                        CALL intchr(k, len, just, j, cdsn(38))
                        !                 fill in nup
                        k = WIbuff(10, dind) - WIbuff(9, dind) - 1
                        CALL intchr(k, len, just, j, cdsn(48))
                        !                 fill in nsa
                        k = (WIbuff((WIbuff(10, dind) + 1), dind) - WIbuff(10, dind) - 2) / 2
                        CALL intchr(k, len, just, j, cdsn(58))
                        !                 fill in nsasp (nsp)
                        k = WIbuff(11, dind) - WIbuff(WIbuff(10, dind) + 1, dind)
                        CALL intchr(k, len, just, j, cdsn(68))
                        !                 fill in ndp
                        k = WIbuff(12, dind) - WIbuff(11, dind) - 2
                        CALL intchr(k, len, just, j, cdsn(78))
                        !                 write out label parms
                        WRITE(sucifl, 99002)(cdsn(j), j = 1, 80)

                        !                 *** add label comments ***

                        IF (atans == 1) THEN
                           WRITE(sucifl, 99002) blnk, blnk, (cstr(i), i = 33, 40)
                           psa = WIbuff(10, dind)
                           samax = WIbuff(psa, dind)
                           IF (samax > 0) THEN
                              i = 0
                              102 i = i + 1
                              psind = psa + (i * 2)
                              dsaind = WIbuff(psind, dind)
                              psaval = WIbuff(psind + 1, dind)
                              CALL zipc(i80, blnk, buff)
                              CALL wdsagy(Messfl, dsaind, buff(5), l, satyp, salen, l, l)
                              !                       be sure label still in memory
                              dind = wdrcgo(Wdmsfl, dsfrec)
                              IF (satyp == 3) salen = salen / 4
                              donfg = 0
                              wrtfg = 0
                              len = 10
                              j = 0
                              jw = 1

                              104 SELECT CASE (satyp)
                              CASE (1)
                              CASE (2)

                                 !                           real type
                                 rval = WRbuff(psaval + j, dind)
                                 CALL decchr(rval, len, just, l, buff(jw * 10 + 1))
                                 IF (j == 7) wrtfg = 1
                                 GOTO 106
                              CASE (3)

                                 !                           character type
                                 WRITE(cdum, 99003) WIbuff(psaval + j, dind)
                                 99003 FORMAT(a4)
                                 l1 = jw * 4 + 9
                                 l2 = l1 + 3
                                 READ(cdum, 99001)(buff(l), l = l1, l2)

                                 !     + + + INPUT FORMATS + + +
                                 99001 FORMAT(4A1)
                                 IF (l2 == 80) wrtfg = 1
                                 GOTO 106
                              END SELECT
                              !                           integer type
                              k = WIbuff(psaval + j, dind)
                              CALL intchr(k, len, just, l, buff(jw * 10 + 1))
                              IF (j == 7) wrtfg = 1

                              106 j = j + 1
                              jw = jw + 1
                              IF (j >= salen) THEN
                                 wrtfg = 1
                                 donfg = 1
                              END IF
                              IF (wrtfg == 1) THEN
                                 WRITE(sucifl, 99002) buff
                                 jw = 0
                                 wrtfg = 0
                                 CALL zipc(i80, blnk, buff)
                              END IF
                              IF (donfg == 0) GOTO 104
                              IF (i < samax) GOTO 102

                           END IF

                           !                   write end label
                           WRITE(sucifl, 99002) blnk, blnk, (cstr(j), j = 49, 52), &
                                 & (cstr(i), i = 33, 40)
                        END IF

                        !                 *** add pointer write here ****

                        IF (dtans == 1) THEN
                           SELECT CASE (dstype)
                           CASE (1)
                           CASE (2)

                              !                     table data, export all tables within data set
                              CALL prwmxe(Messfl, Wdmsfl, sucifl, dsn)

                              GOTO 110
                           CASE (3)
                              GOTO 108
                           CASE (4)
                              GOTO 108
                           CASE (5)

                              !                     DLG data
                              CALL prwmde(Wdmsfl, sucifl, dsn)

                              GOTO 110
                           CASE (6)
                              GOTO 108
                           CASE (7)
                              GOTO 108
                           CASE (8)

                              !                     attribute data
                              CALL prwmae(Wdmsfl, sucifl, dsn)

                              GOTO 110
                           CASE (9)

                              !                     export message dataset
                              CALL prwmme(Wdmsfl, sucifl, dsn)

                              GOTO 110
                           END SELECT

                           !                     timeseries data, determine data avialable for this
                           ! dsn?
                           gpflg = 1
                           CALL wtfndt(Wdmsfl, dsn, gpflg, dsfrec, lsdat, ledat, retcod)

                           IF (retcod/=0) THEN
                              !                       no data to export
                              sgrp = 51
                              CALL pmxtxi(Messfl, Sclu, sgrp, i1, init, i1, i1, [dsn])
                              !                       check exit code
                              CALL zgtret(iret)
                              !                         user wants to get out of here
                              IF (iret == 7) dsn = -1
                           ELSE
                              IF (exdtfg == 0 .AND. dscoun == 1) THEN
                                 !                         ask if global dates to be used
                                 sgrp = 52
                                 exdtfg = 1
                                 CALL qresp(Messfl, Sclu, sgrp, exdtfg)
                                 !                         check exit code
                                 CALL zgtret(iret)
                                 IF (iret == 7) THEN
                                    !                           user wants to get out of here
                                    dsn = -1
                                 ELSE
                                    !                           user continuing, next message should
                                    ! init screen
                                    init = 1
                                 END IF
                                 IF (exdtfg == 1 .AND. dsn > 0) THEN
                                    !                           read global dates
                                    CALL wdatcp(lsdat, exsdat)
                                    CALL wdatcp(ledat, exedat)
                                    CALL datesq(dlen, exsdat, exedat)
                                    !                           check exit code
                                    CALL zgtret(iret)
                                    !                             user wants to get out of here
                                    IF (iret == 7) dsn = -1
                                 END IF
                              END IF

                              IF (dsn > 0) THEN
                                 !                         export this data set
                                 IF (exdtfg == 1) THEN
                                    !                           adjust to global dates based on
                                    ! available data
                                    !                             global export date equal to/later
                                    ! than
                                    !                             start of data sets data, use
                                    ! global date
                                    IF (timchk(exsdat, lsdat) <= 0) CALL wdatcp(exsdat, lsdat)
                                    !                             global export end data equal
                                    ! to/before
                                    !                             end of data sets data, use global
                                    ! date
                                    IF (timchk(exedat, ledat) > 0) CALL wdatcp(exedat, ledat)
                                 ELSE IF (exdtfg == 2) THEN
                                    !                           prompt for dates for each data set
                                    CALL datesq(dlen, lsdat, ledat)
                                    !                           check exit code
                                    CALL zgtret(iret)
                                    IF (iret == 7) THEN
                                       !                             user wants to get out of here
                                       dsn = -1
                                    ELSE
                                       !                             next text message should init
                                       ! screen
                                       init = 1
                                    END IF
                                 END IF

                                 !                           still ok to export
                                 IF (dsn > 0) CALL prwmte(Wdmsfl, sucifl, dsn, lsdat, ledat)
                              END IF
                           END IF

                           GOTO 110

                           !                     this type not available yet
                           108 sgrp = 40
                           CALL pmxtxi(Messfl, Sclu, sgrp, i10, init, i0, i1, [dstype])
                           !                     check exit code
                           CALL zgtret(iret)
                           !                       user wants out
                           IF (iret == 7) dsn = -1

                        END IF

                        !                 write end dsn
                        110 WRITE(sucifl, 99002)(cstr(j), j = 49, 52), (cdsn(i), i = 1, 4)

                        IF (dsn > 0) THEN
                           IF (ipau == 1) THEN
                              !                     pause between dsn's
                              i = i0
                           ELSE
                              !                     fast version
                              i = i1
                           END IF
                           !                   indicate dsn exported
                           sgrp = 41
                           CALL pmxtxi(Messfl, Sclu, sgrp, i10, init, i, i1, [dsn])
                           IF (ipau == 1) THEN
                              !                     check exit code
                              CALL zgtret(iret)
                              !                       user wants out
                              IF (iret == 7) dsn = -1
                           END IF
                        END IF
                     END IF
                  END IF
                  IF (dsn <= 0) THEN

                     !           turn off interrupt
                     i = 16
                     CALL zstcma(i, i0)
                     !           finish message
                     IF (dsn == 0) THEN
                        !             successful export
                        sgrp = 42
                     ELSE IF (dsn < 0) THEN
                        !             export interrupted
                        sgrp = 43
                     END IF
                     CALL prntxt(Messfl, Sclu, sgrp)
                     !           export completed
                     expfg = 1
                     !           close export file
                     CALL qfclos(sucifl, i0)
                     sucifl = 0
                     !           reset data set index
                     IF (DSncnt > 0) THEN
                        !             datasets selected, init index
                        DSnind = 0
                     ELSE
                        !             no data sets selected, set to export all
                        DSnind = -1
                     END IF
                     EXIT Loop_1_2
                  END IF
               END DO
            END IF
         END DO Loop_1_2
      ELSE
         !           no output file to export to
         sgrp = 44
         CALL prntxt(Messfl, Sclu, sgrp)
      END IF
      GOTO 200
   CASE (6)

      !         return to archive screen
      IF (sucifl > 0 .AND. expfg == 0) THEN
         !           export set up, but not yet performed, sure you want to return
         sgrp = 45
         resp = 2
         CALL qresp(Messfl, Sclu, sgrp, resp)
         IF (resp == 2) THEN
            !             user doesnt want out yet, set default to Export option
            resp = 5
         ELSE
            !             user wants out
            resp = 6
         END IF
      END IF
      GOTO 200
   END SELECT

   !         define file for export output
   IF (sucifl > 0) THEN
      !           file opened already, close it
      CALL qfclos(sucifl, i0)
      sucifl = 0
   END IF
   !         open export file
   sgrp = 32
   CALL qfopen(Messfl, Sclu, sgrp, sucifl, retcod)
   !           still no output file opened
   IF (retcod/=0) sucifl = 0

   200 IF (resp/=6) GOTO 100

   !     clear data-set buffer
   DSncnt = 0
   CALL zipi(DSNBMX, i0, DSnbuf)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(80A1)

END SUBROUTINE prwmex


SUBROUTINE wdmdmp(Messfl, Wdmsfl, Sclu)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Sclu
   !
   ! Local variable declarations
   !
   CHARACTER(4), SAVE :: bad
   INTEGER :: bflg, i, i0, i1, icnt, ie, imxrec, inum, ipos, is, ite, j, k, l, olen, pe, ps, &
         & retcod, sgrp, sunit
   CHARACTER(1), SAVE :: blnk
   CHARACTER(4), DIMENSION(512, 4) :: cbuff
   CHARACTER(1), DIMENSION(132) :: cstr
   CHARACTER(1), DIMENSION(4) :: ctmp
   INTEGER, DIMENSION(3) :: cval
   INTEGER, DIMENSION(512, 4) :: ibuff
   INTEGER, SAVE :: imxpos, l132, l6
   INTEGER, DIMENSION(4) :: ival
   CHARACTER(132) :: obuff
   REAL, DIMENSION(512, 4) :: rbuff
   CHARACTER(1), DIMENSION(6), SAVE :: rcd
   REAL :: rval
   CHARACTER(30), SAVE :: str, und
   INTEGER, EXTERNAL :: wdgivl
   EXTERNAL chrchr, intchr, prntxt, qfclos, qfopen, qrespm, zgtret, zipc, zstcma
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Dump WDM file records into flat file with real, integer
   !     and character*4 values.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for ANNIE message file
   !     WDMSFL - Fortran unit number for users WDM file
   !     SCLU   - Cluster containing messages for this routine

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(ibuff(1, 1), rbuff(1, 1)), (ival(1), is), (ival(2), ie), (ival(3), ps), &
         & (ival(4), pe)

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA str/"   INTEGER        REAL   CHAR"/
   DATA und/"-----------------------------"/
   DATA l6, l132, imxpos/6, 132, 29/
   DATA rcd/"R", "E", "C", "O", "R", "D"/
   DATA bad/"----"/, blnk/" "/

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i0 = 0

   !     open output file
   sgrp = 63
   CALL qfopen(Messfl, Sclu, sgrp, sunit, retcod)
   !     make interrupt available
   i = 16
   CALL zstcma(i, i1)

   IF (retcod == 0) THEN
      !       warning message about the dumped data
      sgrp = 61
      CALL prntxt(Messfl, Sclu, sgrp)
      !       check exit
      CALL zgtret(i)
      !         interrupt requested
      IF (i == 7) retcod = 1
   END IF

   IF (retcod == 0) THEN
      !       user still wants to dump, set defaults to dump
      !       (equiv to IVAL)
      is = 1
      ie = 1
      ps = 1
      pe = 512
      !         What to dump? (0 or interrupt if finished)
      50 inum = 4
      sgrp = 62
      CALL qrespm(Messfl, Sclu, sgrp, inum, i1, i1, ival, rval, cval, cstr)
      !         check exit
      CALL zgtret(i)
      !           interrupt requested
      IF (i == 7) is = 0
      IF (is > 0) THEN
         !           wants to dump records, 1st determine max record
         imxrec = wdgivl(Wdmsfl, i1, imxpos)
         !             only process up to last record
         IF (ie > imxrec) ie = imxrec
         !             loop to process up to four records
         60 icnt = is
         k = 1
         Loop_1_1: DO
            !               loop to read records
            IF (icnt <= imxrec) THEN
               !                 valid record to read
               READ(Wdmsfl, REC=icnt)(ibuff(i, k), i = 1, 512)
               DO i = ps, pe
                  !                   loop to process data values
                  WRITE(cbuff(i, k), 99004) ibuff(i, k)
                  99004 FORMAT(a4)
                  READ(cbuff(i, k), 99001) ctmp

                  !     + + + INPUT FORMATS + + +
                  99001 FORMAT(4A1)
                  bflg = 0
                  DO j = 1, 4
                     !                     loop to process characters within data values
                     l = ichar(ctmp(j))
                     !                       turn off high bit
                     IF (l >= 128) l = l - 128
                     !                       can't print this character
                     IF (l < 32 .OR. l > 122) bflg = 1
                  END DO
                  IF (bflg == 1) cbuff(i, k) = bad
               END DO
            END IF
            icnt = icnt + 1
            k = k + 1
            IF (k > 4 .OR. icnt > ie) THEN
               k = k - 1

               ite = is + k - 1
               !             dump results
               CALL zipc(l132, blnk, cstr)
               cstr(1) = "1"
               DO i = is, ite
                  ipos = 17 + (i - is) * 29
                  CALL chrchr(l6, rcd, cstr(ipos))
                  ipos = ipos + 9
                  CALL intchr(i, l6, i0, olen, cstr(ipos))
               END DO
               WRITE(sunit, 99005) cstr
               99005 FORMAT(132A1)
               is = ite + 1
               WRITE(sunit, 99002)(str, i = 1, k)
               WRITE(sunit, 99002)(und, i = 1, k)
               DO i = ps, pe
                  !               position on record loop
                  obuff = " "
                  WRITE(obuff(1:5), 99006) i
                  99006 FORMAT(i5)
                  DO j = 1, k
                     !                 set of 4 records loop
                     ipos = 29 * (j - 1) + 2 * j + 6
                     WRITE(obuff(ipos:ipos + 9), 99007, ERR=62) ibuff(i, j)
                     99007 FORMAT(i10)
                     62 ipos = ipos + 10
                     IF (ibuff(i, j) >= 0) THEN
                        WRITE(obuff(ipos:ipos + 13), 99008, ERR=64) rbuff(i, j)
                        99008 FORMAT(g14.5)
                     ELSE
                        obuff(ipos:ipos + 13) = "     ----     "
                     END IF
                     64 ipos = ipos + 15
                     obuff(ipos:ipos + 3) = cbuff(i, j)
                  END DO
                  WRITE(sunit, 99003) obuff
                  99003 FORMAT(a132)
               END DO
               IF (ie < is) EXIT Loop_1_1
               GOTO 60
            END IF
         END DO Loop_1_1
      END IF
      IF (is > 0) GOTO 50
   END IF

   !     turn off interrupt
   i = 16
   CALL zstcma(i, i0)

   !       close output file
   IF (sunit > 0) CALL qfclos(sunit, i0)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(7X, a29, 2X, a29, 2X, a29, 2X, a29)

END SUBROUTINE wdmdmp


SUBROUTINE bldwrt(Ilen, Tbuff, Init, Iwrt, Donfg)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Ilen
   CHARACTER(1), INTENT(IN), DIMENSION(Ilen) :: Tbuff
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(IN) :: Iwrt
   INTEGER, INTENT(OUT) :: Donfg
   EXTERNAL zbldwr, zgtret
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     write import messages to aide screen for program WDMS

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ILEN   - length of input buffer
   !     TBUFF  - buffer to write to screen
   !     INIT   - initialization flag (-1 - overwrite last line,
   !                                    0 - save previous lines,
   !                                    1 - init whole screen)
   !     IWRT   - write flag (-1 - dont write, 0 - write and wait,
   !                           1 - write and dont wait)
   !     DONFG  - user exit value

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   CALL zbldwr(Ilen, Tbuff, Init, Iwrt, Donfg)
   !     check exit code
   CALL zgtret(Donfg)

END SUBROUTINE bldwrt
