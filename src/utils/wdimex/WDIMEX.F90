!

PROGRAM wdimex
   IMPLICIT NONE
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MAXATT = 9
   !
   ! Local variable declarations
   !
   INTEGER :: amisfg, atmsfl, donflg, dsn, dstyp, eflg, errflg, i, iflg, rdoflg, retcod, seqfil, &
         & wdmsfl
   CHARACTER(64) :: atfnam, flname, pthnam, versn
   CHARACTER(11), DIMENSION(MAXATT), SAVE :: attfil
   CHARACTER(1) :: cresp
   CHARACTER(256) :: wdname
   INTEGER, EXTERNAL :: zlntxt
   EXTERNAL wdbopn, wdflcl, wdmex, wdmim, wdschk
   !
   ! End of declarations
   !
   INCLUDE 'FVERSN.INC'

   !     + + + PURPOSE + + +
   !     Import/export data sets of all types to/from a WDM file.
   !     Create a message file from scratch if one does not exist.

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA attfil/"attr001.seq", "attr051.seq", "attr101.seq", "attr151.seq", "attr201.seq", &
         &"attr251.seq", "attr301.seq", "attr351.seq", "attr401.seq"/

   !     + + + END SPECIFICATIONS + + +

   !     version info for what on unix

   !     open error logging file
   OPEN(UNIT = 99, FILE="error.fil")

   dstyp = 8
   wdmsfl = 35

   !       name of wdm file
   100 WRITE(*, 99004)
   99004 FORMAT(" Enter the wdm file name:")
   READ(*, 99001) wdname
   !       open the old WDMS file (read only, if possible)
   rdoflg = 0
   CALL wdbopn(wdmsfl, wdname, rdoflg, errflg)
   IF (errflg == 0) THEN
      !         open ok
      WRITE(99, 99003) wdname

      !     + + + OUTPUT FORMATS + + +
      99003 FORMAT(/, " Successful open of old WDM file ", a, /)
   ELSE
      Loop_1_1: DO
         !         couldnt open, create, retry, or quit
         !           could not open file, Create, Retry, or Quit?
         WRITE(*, 99005) wdname
         99005 FORMAT(/, " Could not open file ", a, /, " Do you want to: Create it, ", /, &
               &"                 Retry providing the name, or", /, "                 Quit?", /, &
               &" Enter C, R, or Q:")
         READ(*, 99002) cresp
         IF (cresp == "C" .OR. cresp == "c") THEN
            !             create it
            rdoflg = 2
            CALL wdbopn(wdmsfl, wdname, rdoflg, errflg)
            IF (errflg/=0) THEN
               !               failed create
               WRITE(*, 99006) wdname
               99006 FORMAT(/, " *** ERROR:  Unable to create ", a)
               !               send 'em back to beginning
               errflg = 1
            ELSE
               !               wdm file successfully created
               WRITE(99, 99007) wdname
               WRITE(*, 99007) wdname
               !               put attributes on wdm file (y or n)
               WRITE(*, 99008) wdname
               99008 FORMAT(/, " Generally, attribute data sets are found in ", /, &
                     &' message wdm files, not in user''S DATA WDM', /, &
                     &" files.  Do you want to include attribute ", /, " data sets in ", a, /, &
                     &"                 Yes - include attributes", /, &
                     &"                  No - do not include attributes", /, " Enter Y or N:")
               READ(*, 99002) cresp
               IF (cresp == "Y" .OR. cresp == "y") THEN
                  !                 try to add them
                  seqfil = 36
                  !                 enter path name to attribute sequential files
                  WRITE(*, 99009)
                  READ(*, 99001) pthnam
                  WRITE(*, 99010)
                  i = 1
                  102 atfnam = pthnam(1:zlntxt(pthnam)) // attfil(i)
                  OPEN(UNIT = seqfil, FILE=atfnam, STATUS="OLD", ERR=104)
                  WRITE(*, 99012) atfnam
                  WRITE(99, 99012) atfnam
                  CALL wdmim(seqfil, wdmsfl, atmsfl)
                  CLOSE(seqfil)
                  i = i + 1
                  GOTO 106
                  !                     get here on failed open of attribute seq file
                  !                     try a different path name?
                  104 WRITE(*, 99011) atfnam
                  99011 FORMAT(/, " *** ERROR:  Unable to open the attribute", /, &
                        &" ***         sequential file ", a, //, &
                        &" Would you like to try a different path name", /, &
                        &"                 Yes - try different path name", /, &
                        &"                  No - abandon attribute import", /, " Enter Y or N:")
                  READ(*, 99002) cresp
                  IF (cresp == "Y" .OR. cresp == "y") THEN
                     !                       try a different path name
                     WRITE(*, 99009)
                     READ(*, 99001) pthnam
                     WRITE(*, 99010)
                  ELSE
                     !                       no, abandon import of attributes
                     i = MAXATT + 1
                  END IF
                  106 IF (i <= MAXATT) GOTO 102
               END IF
            END IF
            cresp = "C"
         ELSE IF (cresp == "R" .OR. cresp == "r") THEN
            !             try another name
            errflg = 1
         ELSE IF (cresp == "Q" .OR. cresp == "q") THEN
            !             user wants out
            errflg = -1
         END IF
         IF (cresp == "C" .OR. cresp == "c" .OR. cresp == "R" .OR. cresp == "r" .OR. cresp == &
               "Q" .OR. &
               & cresp == "q") EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (errflg == 1) GOTO 100

   IF (errflg == 0) THEN
      !       see if attributes are on this WDM file
      amisfg = 0
      dsn = 4
      Loop_1_4: DO
         dsn = dsn + 1
         CALL wdschk(wdmsfl, dsn, dstyp, i, i, retcod)
         !           cluster does not exist or wrong type, attributes missing
         IF (retcod/=0) amisfg = 1
         IF (dsn >= 10 .OR. amisfg/=0) THEN

            IF (amisfg == 1) THEN
               !         attributes not on this WDM file, where are they?
               WRITE(99, 99016) wdname
               WRITE(*, 99016) wdname
               !           try to find message file containing attributes
               110 errflg = 0
               amisfg = 0
               !           enter name of wdm attribute message file
               WRITE(*, 99017)
               99017 FORMAT(" Enter name of a wdm file with attribute data sets", /, &
                     &" (leave blank if none exists.):")
               READ(*, 99001) atfnam
               IF (atfnam/=" ") THEN
                  !             try to open file entered
                  atmsfl = 36
                  rdoflg = 0
                  CALL wdbopn(atmsfl, atfnam, rdoflg, errflg)
                  IF (errflg == 0) THEN
                     !               see if attributes on this WDM file
                     dsn = 4
                     Loop_2_2: DO
                        dsn = dsn + 1
                        CALL wdschk(atmsfl, dsn, dstyp, i, i, retcod)
                        IF (retcod/=0) THEN
                           !                   cluster does not exist, attributes missing
                           amisfg = 1
                           !                   file was opened, but attributes not found, close file
                           CALL wdflcl(atmsfl, retcod)
                           WRITE(*, 99018) atfnam
                           99018 FORMAT(/, " *** ERROR:  file ", a, /, &
                                 &" ***         was opened, but attributes not found.")
                        END IF
                        IF (dsn >= 10 .OR. amisfg/=0) THEN
                           IF (amisfg == 0) THEN
                              !                 attributes available
                              WRITE(99, 99013) atfnam
                              WRITE(*, 99013) atfnam
                           END IF
                           EXIT Loop_2_2
                        END IF
                     END DO Loop_2_2
                  ELSE
                     !               couldnt open file
                     WRITE(*, 99019) atfnam
                     99019 FORMAT(/, " *** ERROR:  file ", a, /, &
                           " ***         could not be opened.")
                     errflg = -1
                  END IF
                  IF (amisfg/=0 .OR. errflg/=0) THEN
                     Loop_2_3: DO
                        !               give them another chance
                        !                 try another file (Y or N)
                        WRITE(*, 99020)
                        99020 FORMAT(/, " Would you like to try another wdm file?", /, &
                              &"                 Yes - try another wdm file", /, &
                              &"                  No - give up and exit program", /, &
                              &" Enter Y or N:")
                        READ(*, 99002) cresp
                        IF (cresp == "Y" .OR. cresp == "y") THEN
                           errflg = 1
                        ELSE IF (cresp == "N" .OR. cresp == "n") THEN
                           errflg = -1
                        END IF
                        IF (cresp == "Y" .OR. cresp == "y" .OR. cresp == "N" .OR. cresp == "n") THEN
                           EXIT Loop_2_3
                        END IF
                     END DO Loop_2_3
                  END IF
               ELSE
                  !             blank name, get 'em outta here, attributes required
                  errflg = -1
                  WRITE(*, 99021)
                  99021 FORMAT(/, " *** ERROR:  a wdm file containing the attribute ", &
                        &"data sets is required to import", /, &
                        &" ***         or export data sets.")
               END IF
               IF (errflg == 1) GOTO 110
            ELSE
               !         attributes exist on this WDM file
               atmsfl = wdmsfl
            END IF
            EXIT Loop_1_4
         END IF
      END DO Loop_1_4
   END IF

   IF (errflg == 0) THEN
      !       import, export, or done
      seqfil = 40
      Loop_1_5: DO
         donflg = 0
         errflg = 0
         iflg = 0
         eflg = 0
         !         Import, Export, or Return?
         WRITE(*, 99022)
         99022 FORMAT(/, " Do you want to: Import data to your wdm file,", /, &
               &"                 Export data from your wdm file, or", /, &
               &"                 Return to the operating system?", /, " Enter I, E, or R:")
         READ(*, 99002) cresp

         IF (cresp == "I" .OR. cresp == "i") THEN
            !           importing
            iflg = 1
         ELSE IF (cresp == "E" .OR. cresp == "e") THEN
            !           exporting
            eflg = 1
         ELSE IF (cresp == "R" .OR. cresp == "r") THEN
            !           return to operating system
            donflg = 2
         ELSE
            !           invalid answer
            donflg = 1
         END IF
         IF (donflg == 0) THEN
            !           either import or export
            IF (iflg == 1) THEN
               !             enter name of import file
               WRITE(*, 99023)
               99023 FORMAT(/, " Enter name of existing archive file to be imported:")
            ELSE IF (eflg == 1) THEN
               !             enter name of export file
               WRITE(*, 99024)
               99024 FORMAT(/, " Enter name of new archive file for exported data:")
            END IF
            READ(*, 99001) flname
            !           try to open file specified
            seqfil = 37
            IF (iflg == 1) THEN
               OPEN(UNIT = seqfil, FILE=flname, STATUS="OLD", ERR=120)
            ELSE IF (eflg == 1) THEN
               OPEN(UNIT = seqfil, FILE=flname, STATUS="NEW", ERR=120)
            END IF

            GOTO 130

            !             get here on bad file specified
            120 IF (eflg == 1) THEN
               !               can't export to existing file
               WRITE(*, 99025) flname
               99025 FORMAT(/, " *** ERROR:  archive export file ", a, /, &
                     &" ***         already exists, a new file is required.")
            ELSE
               !               couldn't find file to import
               WRITE(*, 99026) flname
               99026 FORMAT(/, " *** ERROR:  archive import file ", a, /, &
                     &" ***         could not be opened.")
            END IF
            errflg = 1

            130 IF (errflg == 0) THEN
               !               successful open of import/export file
               IF (iflg == 1) THEN
                  !                 do import
                  WRITE(*, 99014) flname
                  WRITE(99, 99014) flname
                  CALL wdmim(seqfil, wdmsfl, atmsfl)
               ELSE IF (eflg == 1) THEN
                  !                 do export
                  WRITE(*, 99015) flname
                  WRITE(99, 99015) flname
                  CALL wdmex(seqfil, wdmsfl, atmsfl)
               END IF
            END IF
         END IF

         IF (donflg > 1) EXIT Loop_1_5
      END DO Loop_1_5
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a64)
   99002 FORMAT(a1)
   99007 FORMAT(/, " Successful creation of WDM file ", a, /)
   99009 FORMAT(/, " Enter the path name of the directory that", /, &
         &" contains the attribute sequential files:")
   99010 FORMAT(" ")
   99012 FORMAT(" Importing attribute file ", a)
   99013 FORMAT(" Attributes from WDM file ", a)
   99014 FORMAT(/, " Importing from file ", a, /)
   99015 FORMAT(/, " Exporting to file ", a, /)
   99016 FORMAT(/, " Attribute data sets not in ", a)

END PROGRAM wdimex


SUBROUTINE wdmim(Sucifl, Wdmsfl, Atmsfl)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Import data sets (clusters) from sequential file to WDM file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Sucifl
   INTEGER :: Wdmsfl
   INTEGER :: Atmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SUCIFL - Fortran unit number of sequential import file
   !     WDMSFL - Fortran unit number of WDM file
   !     ATMSFL - Fortran unit number of WDM file containing attributes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(1), DIMENSION(3), SAVE :: cclu, cdat, cdsn, cend, clab
   CHARACTER(1), DIMENSION(36), SAVE :: cdstyp
   INTEGER, SAVE :: i10, i3, i4, i6, i80

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(160) :: buff
   INTEGER :: clu, clutyp, donfg, dsfrec, i, j, k, ndn, ndp, nsa, nsp, nup, psa, retcod, saind, &
         & salen, satyp, skipfg
   CHARACTER(1) :: cresp
   INTEGER, DIMENSION(10) :: ival
   REAL, DIMENSION(10) :: rval

   !  + + + FUNCTIONS + + +
   REAL, EXTERNAL :: chrdec
   INTEGER, EXTERNAL :: chrint, lenstr, strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i3, i4, i6, i10, i80/3, 4, 6, 10, 80/
   DATA cclu, cdsn, cend/"C", "L", "U", "D", "S", "N", "E", "N", "D"/
   DATA clab, cdat/"L", "A", "B", "D", "A", "T"/
   DATA cdstyp/"T", "I", "M", "E", "T", "A", "B", "L", "S", "C", "H", "E", "P", "R", "O", "J", &
         & "V", "E", "C", "T", "R", "A", "S", "T", "S", "P", "T", "I", "A", "T", "T", "R", "M", "E"&
         , &
         &"S", "S"/

   !  + + + EXTERNALS + + +
   EXTERNAL prwmai, prwmdi, prwmsi, prwmti, prwmxi, wdbsac, wdbsai, wdbsar, wdbsgx, wddsck, &
         & wddsdl, wdlbax

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     general info
   WRITE(*, 99002)
   WRITE(99, 99002)

   !     loop to write out general comments
   donfg = 0
   Loop_1_1: DO
      READ(Sucifl, 99001)(buff(i), i = 1, i80)
      IF (strfnd(i4, buff, i3, cclu) == 0 .AND. strfnd(i4, buff, i3, cdsn) == 0) THEN
         !         general comment line, write it to terminal and log file
         i = lenstr(i80, buff)
         WRITE(*, 99008)(buff(j), j = 1, i)
         WRITE(99, 99008)(buff(j), j = 1, i)
      ELSE
         donfg = 1
      END IF
      IF (donfg/=0) THEN
         WRITE(*, 99008)
         WRITE(99, 99008)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

   !       process a cluster
   100 clu = chrint(i6, buff(11))
   i = 36
   j = strfnd(i, cdstyp, i4, buff(27))
   clutyp = 1 + ((j - 1) / 4)
   ndn = chrint(i3, buff(38))
   IF (ndn == 0) ndn = 10
   nup = chrint(i3, buff(48))
   IF (nup == 0) nup = 20
   nsa = chrint(i3, buff(58))
   IF (nsa == 0) nsa = 20
   nsp = chrint(i3, buff(68))
   IF (nsp == 0) nsp = 50
   ndp = chrint(i3, buff(78))
   IF (ndp == 0) ndp = 100

   WRITE(*, 99003) clu
   WRITE(99, 99003) clu

   !       loop to find valid cluster to write or skip
   skipfg = 0
   CALL wddsck(Wdmsfl, clu, dsfrec, retcod)
   IF (dsfrec > 0) THEN
      !         cluster exists, change, skip, add, or overwrite data?
      WRITE(*, 99004)
      WRITE(99, 99004)
      Loop_1_2: DO
         !           Skip, Overwrite, or Abort import?
         WRITE(*, 99010)
         99010 FORMAT(" Do you want to:  Skip this data set,", /, &
               &"                  Overwrite the existing data, or", /, &
               &"                  Abandon the import?", /, " Enter S, O, or A:")
         READ(*, 99001) cresp
         IF (cresp == "S" .OR. cresp == "s" .OR. cresp == "O" .OR. cresp == "o" .OR. cresp == &
               "A" .OR. &
               & cresp == "a") THEN
            IF (cresp == "S" .OR. cresp == "s") THEN
               !           skip cluster
               WRITE(99, 99011)
               99011 FORMAT(" Skipping dsn/clu")
               skipfg = 2
            ELSE IF (cresp == "O" .OR. cresp == "o") THEN
               !           overwrite cluster
               CALL wddsdl(Wdmsfl, clu, retcod)
               WRITE(99, 99012)
               99012 FORMAT(" Overwriting dsn/clu")
               skipfg = 0
            ELSE
               !           aborting import
               WRITE(99, 99013)
               99013 FORMAT(" Abandoning import")
               skipfg = 5
            END IF
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

   IF (skipfg == 0) THEN
      !         copy label from import file to new cluster, first add label
      CALL wdlbax(Wdmsfl, clu, clutyp, ndn, nup, nsa, nsp, ndp, psa)
      Loop_1_3: DO
         !         next attributes
         READ(Sucifl, 99001)(buff(i), i = 1, i80)
         donfg = strfnd(i3, buff(3), i3, cdat)
         IF (strfnd(i3, buff(3), i3, clab)/=0 .OR. donfg/=0) THEN

            IF (donfg == 0) THEN
               !           'LABEL' found in 30 loop, now in attributes
               retcod = 0
               105 READ(Sucifl, 99001)(buff(i), i = 1, i80)
               !             are we at end?
               IF (strfnd(i3, buff(3), i3, cend) > 0) THEN
                  !               yes, get out of this loop
                  donfg = 2
                  saind = 0
               ELSE
                  !               which attribute
                  CALL wdbsgx(Atmsfl, buff(5), saind, satyp, salen)
               END IF
               IF (saind > 0) THEN
                  !               valid attribute type
                  SELECT CASE (satyp)
                  CASE (1)
                  CASE (2)

                     !                 real attribute
                     j = 1
                     DO i = 1, salen
                        j = j + 10
                        IF (j > i80) THEN
                           j = j + 10
                           READ(Sucifl, 99001)(buff(k), k = 81, 160)
                        END IF
                        rval(i) = chrdec(i10, buff(j))
                     END DO
                     CALL wdbsar(Wdmsfl, clu, Atmsfl, saind, salen, rval, retcod)
                     GOTO 110
                  CASE (3)

                     !                 character attribute
                     IF ((salen + 12) > i80) READ(Sucifl, 99001)(buff(k), k = 81, 148)
                     CALL wdbsac(Wdmsfl, clu, Atmsfl, saind, salen, buff(13), retcod)
                     GOTO 110
                  END SELECT

                  !                 integer attribute
                  j = 1
                  DO i = 1, salen
                     j = j + 10
                     IF (j > i80) THEN
                        j = j + 10
                        READ(Sucifl, 99001)(buff(k), k = 81, 160)
                     END IF
                     ival(i) = chrint(i10, buff(j))
                  END DO
                  CALL wdbsai(Wdmsfl, clu, Atmsfl, saind, salen, ival, retcod)

               ELSE IF (donfg == 0) THEN
                  !               unknown attribute
                  retcod = 1
               END IF

               110 IF (retcod/=0) THEN
                  !               problem writing out attributes
                  WRITE(*, 99005) retcod
                  WRITE(99, 99005) retcod
                  retcod = 0
               END IF
               IF (donfg == 0) GOTO 105
               WRITE(*, 99006)
               WRITE(99, 99006)
            ELSE
               !           no attributes found to write on a new cluster, skip
               WRITE(*, 99007)
               WRITE(99, 99007)
               skipfg = 2
            END IF
            EXIT Loop_1_3
         END IF
      END DO Loop_1_3

      !         **** ADD POINTERS HERE SOMEDAY ****

   END IF

   IF (skipfg/=2 .AND. skipfg/=5) THEN
      !         skip to data
      donfg = 0
      Loop_1_4: DO
         READ(Sucifl, 99001)(buff(i), i = 1, i80)
         IF (strfnd(i3, buff, i3, cend) > 0) donfg = 1
         IF (strfnd(i3, buff(3), i3, cdat)/=0 .OR. donfg/=0) THEN

            IF (donfg == 0) THEN
               !           message file data data exists, now input it
               IF (clutyp == 1) THEN
                  !             timeseries type data
                  CALL prwmti(Wdmsfl, Sucifl, clu, retcod)
               ELSE IF (clutyp == 2) THEN
                  !             table type data
                  CALL prwmxi(Atmsfl, Wdmsfl, Sucifl, clu, retcod)
               ELSE IF (clutyp == 5) THEN
                  !             vector (DLG) type data
                  CALL prwmdi(Wdmsfl, Sucifl, clu, retcod)
               ELSE IF (clutyp == 8) THEN
                  !             attribute type data
                  CALL prwmai(Wdmsfl, Sucifl, clu, retcod)
               ELSE IF (clutyp == 9) THEN
                  !             message type data
                  CALL prwmsi(Wdmsfl, Sucifl, clu, retcod)
               END IF
               IF (retcod/=0) THEN
                  !             problems with import, let user know
                  WRITE(*, 99014) retcod
                  WRITE(99, 99014) retcod
               ELSE
                  !             import complete, no problems
                  WRITE(*, 99015)
                  WRITE(99, 99015)
               END IF
            END IF
            EXIT Loop_1_4
         END IF
      END DO Loop_1_4
   END IF

   IF (skipfg/=5) THEN
      Loop_1_5: DO
         !         not aborting, look for more clusters
         READ(Sucifl, 99001, END=200)(buff(i), i = 1, i80)
         !           WRITE (*,1000) (BUFF(I),I=1,I80)
         IF (strfnd(i4, buff, i3, cclu)/=0 .OR. strfnd(i4, buff, i3, cdsn)/=0) EXIT Loop_1_5
      END DO Loop_1_5
   END IF
   IF (skipfg/=5) GOTO 100
   !     close import file
   200 CLOSE(Sucifl)
   !     end of file, all clusters copied
   WRITE(*, 99009)
   WRITE(99, 99009)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(80A1)

   !     + + + OUTPUT FORMATS + + +
   99002 FORMAT(" General information from the IMPORT file:")
   99003 FORMAT(" Importing DSN/CLU number ", i5, ".")
   99004 FORMAT(" This DSN/CLU already exists.")
   99005 FORMAT(" *** Error on LABEL/ADD, return code:", i5, ".")
   99006 FORMAT("           attributes complete")
   99007 FORMAT(" *** Error, no attrib. for new DSN on IMPORT file.")
   99008 FORMAT(1X, 80A1)
   99009 FORMAT(/, " Import of DSN/CLUs complete.", /)
   99014 FORMAT(/, " *** ERROR:  problems with import, return code =", i6, /, &
         &"             Review file ERROR.FIL for details.")
   99015 FORMAT("           data complete -- no problems ")

END SUBROUTINE wdmim


SUBROUTINE wdmex(Sucifl, Wdmsfl, Atmsfl)
   USE iso_fortran_env, ONLY: INT32
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Export data sets (clusters) from WDM file to sequential file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Sucifl
   INTEGER :: Wdmsfl
   INTEGER :: Atmsfl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SUCIFL - Fortran unit number of sequential export file
   !     WDMSFL - Fortran unit number of WDM file
   !     ATMSFL - Fortran unit number of WDM file containing attributes

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'CFBUFF.INC'
   INCLUDE 'CDRLOC.INC'

   !  + + + SAVES + + +
   CHARACTER(1), SAVE :: blnk
   CHARACTER(1), DIMENSION(3), SAVE :: cdsn, chclu, cndn, cndp, cnsa, cnsp, cnup
   CHARACTER(1), DIMENSION(36), SAVE :: cdstyp
   CHARACTER(1), DIMENSION(4), SAVE :: chtyp
   CHARACTER(1), DIMENSION(52), SAVE :: cstr
   INTEGER, SAVE :: gpflg, i80, just

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ans, clmxtp, clu, cluind, clunxt, clutyp, dind, donfg, drec, dsaind, dsfrec, ftgrp, &
         & ftsbyr, i, j, jw, k, l, l1, l2, len, pfclu, psa, psaval, psind, retcod, rndp, rtgrp,&
         & rtsbyr, salen, samax, satyp, updatr, wrtfg
   CHARACTER(1), DIMENSION(80) :: buff, cclu
   CHARACTER(4) :: cdum
   CHARACTER(1) :: cresp
   INTEGER, DIMENSION(6) :: ledat, lsdat
   REAL :: r

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i80, just, gpflg/80, 0, 1/
   DATA cdstyp/"T", "I", "M", "E", "T", "A", "B", "L", "S", "C", "H", "E", "P", "R", "O", "J", &
         & "V", "E", "C", "T", "R", "A", "S", "T", "S", "P", "T", "I", "A", "T", "T", "R", "M", "E"&
         , &
         &"S", "S"/
   DATA blnk/" "/
   DATA cstr/"W", "D", "M", "S", "F", "L", " ", " ", "D", "A", "T", "E", " ", " ", " ", " ", "S", &
         &"Y", "S", "T", "E", "M", " ", " ", "C", "O", "M", "M", "E", "N", "T", " ", "L", "A", "B", &
         &"E", "L", " ", " ", " ", "P", "O", "I", "N", "T", " ", " ", " ", "E", "N", "D", " "/
   DATA chclu, cdsn, chtyp/"C", "L", "U", "D", "S", "N", "T", "Y", "P", "E"/
   DATA cndn, cnup/"N", "D", "N", "N", "U", "P"/
   DATA cnsa, cnsp, cndp/"N", "S", "A", "N", "S", "P", "N", "D", "P"/

   !  + + + EXTERNALS + + +
   EXTERNAL chrchr, decchr, intchr, prwmae, prwmde, prwmme, prwmte, prwmxe, wddsck, wdsagy, &
         & wtfndt, wtgprv, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     write out general headings
   !     date
   WRITE(Sucifl, 99003)(cstr(i), i = 9, 16)
   !     wdmsfl
   WRITE(Sucifl, 99003)(cstr(i), i = 1, 8)
   !     system
   WRITE(Sucifl, 99003)(cstr(i), i = 17, 24)
   !     comment
   WRITE(Sucifl, 99003)(cstr(i), i = 25, 32)

   !     prompt for comment lines
   WRITE(*, 99012)
   99012 FORMAT(/, ' Enter comment line(s) for export file, use "Enter" ', /, &
         &" (carriage return) to quit:", /)
   Loop_1_2: DO
      CALL zipc(i80, blnk, buff)
      READ(*, 99002) buff
      i = lenstr(i80, buff)
      IF (i > 0) WRITE(Sucifl, 99003) blnk, blnk, (buff(j), j = 1, i)
      IF (i <= 0) THEN
         !     end comments
         WRITE(Sucifl, 99003)(cstr(j), j = 49, 52), (cstr(i), i = 25, 32)

         WRITE(99, 99005)
         99005 FORMAT(" Completed export of headers and comments", /)
         DO

            !       archive all or selected clusters?
            WRITE(*, 99013)
            99013 FORMAT(/, " Export All or Selected dsn/clu (A or S)?")
            READ(*, 99002) cresp
            ans = 1
            IF (cresp == "A" .OR. cresp == "a") THEN
               cluind = -1
               clunxt = 0
               clmxtp = 9
               clu = 0
            ELSE IF (cresp == "S" .OR. cresp == "s") THEN
               cluind = 0
            ELSE
               ans = 0
            END IF
            IF (ans/=0) THEN

               clutyp = 0

               updatr = 0
               DO
                  !     write cluster loop
                  IF (cluind == -1) THEN
                     Loop_4_1: DO
                        !         get next cluster to archive from directory
                        IF (clunxt == 0) THEN
                           !             no clusters of current type, try next one
                           clutyp = clutyp + 1
                           IF (clutyp <= clmxtp) THEN
                              !               get directory record
                              drec = 1
                              dind = wdrcgo(Wdmsfl, drec)
                              pfclu = PTsnum + (clutyp - 1) * 2 + 1
                              clunxt = WIbuff(pfclu, dind)
                           END IF
                        END IF
                        IF (clunxt/=0 .OR. clutyp >= clmxtp) THEN

                           clu = clunxt

                           IF (clu > 0) THEN
                              !           get next cluster
                              CALL wddsck(Wdmsfl, clu, drec, retcod)
                              dind = wdrcgo(Wdmsfl, drec)
                              clunxt = WIbuff(2, dind)
                           END IF
                           EXIT Loop_4_1
                        END IF
                     END DO Loop_4_1

                  ELSE
                     !         specify cluster/data set to export, 0 to end
                     WRITE(*, 99014)
                     99014 FORMAT(/, " Enter dsn/clu to export (0 to indicate export ", &
                           "complete):")
                     READ(*, *) clu
                  END IF
                  IF (clu > 0) THEN
                     !         another cluster to export
                     CALL wddsck(Wdmsfl, clu, dsfrec, retcod)
                     IF (dsfrec == 0) THEN
                        !           cluster doesnt exist
                        WRITE(*, 99008) clu
                        WRITE(99, 99008) clu
                     ELSE
                        dind = wdrcgo(Wdmsfl, dsfrec)
                        !           init template cluster record
                        CALL zipc(i80, blnk, cclu)
                        !           fill in type
                        clutyp = WIbuff(6, dind)
                        !           assume no attribute update for this one
                        IF (clutyp == 1) THEN
                           IF (updatr <= 1) THEN
                              !               update ATTRs and PTRs (Yes,No,All,Xnone)
                              WRITE(*, 99015)
                              99015 FORMAT(/, " Do you want to update attributes and pointers?", /,    &
                                    &"      Yes - update for this data set,", /, &
                                    &"       No - not for this data set,", /, &
                                    &"      All - update all data sets, do not ask again,", /, &
                                    &"    Xnone - update no data sets, do not ask again", /, &
                                    &"   (Note: if Yes or All are selected, wdimex will ", /, &
                                    &'          attempt to provide "better" values for ', /, &
                                    &"          attributes tsbyr, tgroup, and vbtime and", /, &
                                    &"          the number of data group pointers.", /, &
                                    &" Enter Y, N, A, or X:")
                              READ(*, 99002) cresp
                              IF (cresp == "N" .OR. cresp == "n") THEN
                                 updatr = 0
                              ELSE IF (cresp == "Y" .OR. cresp == "y") THEN
                                 updatr = 1
                              ELSE IF (cresp == "A" .OR. cresp == "a") THEN
                                 updatr = 3
                              ELSE IF (cresp == "X" .OR. cresp == "x") THEN
                                 updatr = 2
                              ELSE
                                 !                 assume no
                                 updatr = 0
                              END IF
                           END IF
                           IF (mod(updatr, 2) == 1) CALL wtgprv(Wdmsfl, clu, 99, rtsbyr, rtgrp, &
                                 & rndp)
                        ELSE
                           !             dont know how to update non timeseries
                           updatr = 0
                        END IF
                        dind = wdrcgo(Wdmsfl, dsfrec)
                        !           type of cluster being exported
                        j = 4 * (clutyp - 1) + 1
                        WRITE(99, 99006) clu, (cdstyp(i), i = j, j + 3)
                        WRITE(*, 99006) clu, (cdstyp(i), i = j, j + 3)

                        i = 3
                        IF (clutyp == 9) THEN
                           !             use CLUster as header for start of data
                           CALL chrchr(i, chclu, cclu)
                        ELSE
                           !             use DSN as header for start of data
                           CALL chrchr(i, cdsn, cclu)
                        END IF
                        len = 6
                        CALL intchr(clu, len, just, j, cclu(11))
                        i = 4
                        CALL chrchr(i, chtyp, cclu(21))
                        j = 4 * (clutyp - 1) + 1
                        CALL chrchr(i, cdstyp(j), cclu(27))
                        !           fill in ndn
                        k = WIbuff(9, dind) - WIbuff(8, dind) - 1
                        len = 3
                        CALL chrchr(len, cndn, cclu(34))
                        CALL intchr(k, len, just, j, cclu(38))
                        !           fill in nup
                        k = WIbuff(10, dind) - WIbuff(9, dind) - 1
                        CALL chrchr(len, cnup, cclu(44))
                        CALL intchr(k, len, just, j, cclu(48))
                        !           fill in nsa
                        k = (WIbuff((WIbuff(10, dind) + 1), dind) - WIbuff(10, dind) - 2) / 2
                        CALL chrchr(len, cnsa, cclu(54))
                        CALL intchr(k, len, just, j, cclu(58))
                        !           fill in nsasp (nsp)
                        k = WIbuff(11, dind) - WIbuff(WIbuff(10, dind) + 1, dind)
                        CALL chrchr(len, cnsp, cclu(64))
                        CALL intchr(k, len, just, j, cclu(68))
                        !           fill in ndp
                        IF (mod(updatr, 2) == 1) THEN
                           !             revised number of data pointers
                           k = rndp
                        ELSE
                           k = WIbuff(12, dind) - WIbuff(11, dind) - 2
                        END IF
                        CALL chrchr(len, cndp, cclu(74))
                        CALL intchr(k, len, just, j, cclu(78))
                        !           write out label parms
                        WRITE(Sucifl, 99003)(cclu(j), j = 1, 80)

                        !           *** add label comments ***

                        WRITE(Sucifl, 99003) blnk, blnk, (cstr(i), i = 33, 40)
                        psa = WIbuff(10, dind)
                        samax = WIbuff(psa, dind)
                        IF (samax > 0) THEN
                           IF (mod(updatr, 2) == 1) THEN
                              !               be sure to write out TGROUP and TSBYR
                              ftgrp = 0
                              ftsbyr = 0
                           ELSE
                              !               no updates, dont care
                              ftgrp = 1
                              ftsbyr = 1
                           END IF
                           i = 0
                           2 i = i + 1
                           psind = psa + (i * 2)
                           dsaind = WIbuff(psind, dind)
                           psaval = WIbuff(psind + 1, dind)
                           CALL zipc(i80, blnk, buff)
                           CALL wdsagy(Atmsfl, dsaind, buff(5), l, satyp, salen, l, l)
                           !               be sure label still in memory
                           dind = wdrcgo(Wdmsfl, dsfrec)
                           IF (satyp == 3) salen = salen / 4
                           donfg = 0
                           wrtfg = 0
                           len = 10
                           j = 0
                           jw = 1

                           4 SELECT CASE (satyp)
                           CASE (1)
                           CASE (2)

                              !                   real type
                              r = WRbuff(psaval + j, dind)
                              CALL decchr(r, len, just, l, buff(jw * 10 + 1))
                              IF (j == 7) wrtfg = 1
                              GOTO 6
                           CASE (3)

                              !                   character type
                              WRITE(cdum, 99007) WIbuff(psaval + j, dind)
                              99007 FORMAT(a4)
                              l1 = jw * 4 + 9
                              l2 = l1 + 3
                              READ(cdum, 99001)(buff(l), l = l1, l2)

                              !     + + + INPUT FORMATS + + +
                              99001 FORMAT(4A1)
                              IF (l2 == 80) wrtfg = 1
                              GOTO 6
                           END SELECT
                           !                   integer type
                           k = WIbuff(psaval + j, dind)
                           !                     fixes bad vbtime values from illinois
                           IF (dsaind == 85 .AND. k == 0) k = 2
                           IF (dsaind == 34 .AND. ftgrp == 0) THEN
                              k = rtgrp
                              ftgrp = 1
                           END IF
                           IF (dsaind == 27 .AND. ftsbyr == 0) THEN
                              k = rtsbyr
                              ftsbyr = 1
                           END IF
                           CALL intchr(k, len, just, l, buff(jw * 10 + 1))
                           IF (j == 7) wrtfg = 1

                           6 j = j + 1
                           jw = jw + 1
                           IF (j >= salen) THEN
                              wrtfg = 1
                              donfg = 1
                           END IF
                           IF (wrtfg == 1) THEN
                              WRITE(Sucifl, 99003) buff
                              jw = 0
                              wrtfg = 0
                              CALL zipc(i80, blnk, buff)
                           END IF
                           IF (donfg == 0) GOTO 4
                           IF (i < samax) GOTO 2
                        END IF
                        IF (ftgrp == 0) WRITE(Sucifl, 99004) "TGROUP", rtgrp
                        IF (ftsbyr == 0) WRITE(Sucifl, 99004) "TSBYR ", rtsbyr

                        !           write end label
                        WRITE(Sucifl, 99003) blnk, blnk, (cstr(j), j = 49, 52), (cstr(i), i = 33, &
                              40)

                        !           *** add pointer write here ****

                        IF (clutyp == 1) THEN
                           !             timseries data set
                           !             what data is avialable for this dsn?
                           CALL wtfndt(Wdmsfl, clu, gpflg, dsfrec, lsdat, ledat, retcod)
                           IF (retcod/=0) THEN
                              !               no data to export
                              WRITE(*, 99010) clu
                              WRITE(99, 99010) clu
                           ELSE
                              !               export the data
                              CALL prwmte(Wdmsfl, Sucifl, clu, lsdat, ledat)
                           END IF
                        ELSE IF (clutyp == 2) THEN
                           !             table type data
                           CALL prwmxe(Atmsfl, Wdmsfl, Sucifl, clu)
                        ELSE IF (clutyp == 5) THEN
                           !             vector (DLG) data cluster
                           CALL prwmde(Wdmsfl, Sucifl, clu)
                        ELSE IF (clutyp == 8) THEN
                           !             attribute data cluster
                           CALL prwmae(Wdmsfl, Sucifl, clu)
                        ELSE IF (clutyp == 9) THEN
                           !             message file cluster
                           CALL prwmme(Wdmsfl, Sucifl, clu)
                        END IF

                        !           write end cluster
                        WRITE(Sucifl, 99003)(cstr(j), j = 49, 52), (cclu(i), i = 1, 4)

                        !           indicate cluster exported
                        WRITE(*, 99009) clu
                        WRITE(99, 99009) clu

                     END IF
                  END IF
                  IF (clu <= 0) THEN

                     !     all done, close export file
                     CLOSE(Sucifl)

                     WRITE(99, 99011)
                     99011 FORMAT(/, " Export of specified DSN/CLUs complete.")
                     EXIT Loop_1_2
                  END IF
               END DO
            END IF
         END DO
      END IF
   END DO Loop_1_2
   99002 FORMAT(80A1)

   !     + + + OUTPUT FORMATS + + +
   99003 FORMAT(80A1)
   99004 FORMAT(4X, a6, i10)
   99006 FORMAT(" Beginning export of DSN/CLU ", i5, " type is ", 4A1)
   99008 FORMAT(" DSN/CLU ", i5, " does not exist")
   99009 FORMAT(" Completed export of DSN/CLU ", i5)
   99010 FORMAT(" No data to export for DSN/CLU ", i5)

END SUBROUTINE wdmex
