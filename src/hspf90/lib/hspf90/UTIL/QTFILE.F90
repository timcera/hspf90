!     qtfile.f 2.1 9/4/91

SUBROUTINE qfopen(Mfile, Sclu, Sgrp, Dafl, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine reads file specifications from the ANNIE message file
   !     and opens the files.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mfile
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   INTEGER, INTENT(OUT) :: Dafl
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MFILE  - Fortran unit number of message file
   !     SCLU   - screen cluster number on WDM-message file
   !     SGRP   - screen group number in cluster
   !     DAFL   - Fortran unit number for the file opened
   !     RETCOD - return code, 0 if file opened, else non-zero

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(64) :: flnext
   INTEGER :: i, prtflg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL qfopfn, zipc

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     set print flag to try to fix error in QFOPFN
   prtflg = 2

   !     initialize external file name to blank
   i = 64
   blnk = " "
   CALL zipc(i, blnk, flnext)

   CALL qfopfn(Mfile, Sclu, Sgrp, flnext, prtflg, Dafl, Retcod)

END SUBROUTINE qfopen


SUBROUTINE qfopfn(Mfile, Sclu, Sgrp, Flnext, Prtflg, Dafl, Retcod)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine reads file specifications from the ANNIE message file
   !     and opens the files.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mfile
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Sgrp
   CHARACTER(1), INTENT(INOUT), DIMENSION(64) :: Flnext
   INTEGER, INTENT(IN) :: Prtflg
   INTEGER, INTENT(OUT) :: Dafl
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MFILE  - Fortran unit number of message file
   !     SCLU   - screen cluster number on WDM-message file
   !     SGRP   - screen group number in cluster
   !     FLNEXT - name of file to open (original QFOPEN initializes this
   !              to blank, user may supply a name from an external routine)
   !     PRTFLG - print flag, 0 - no print, calling routine prints message,
   !                          1 - print message, dont try to fix error,
   !                          2 - print message and try to fix error
   !     DAFL   - Fortran unit number for the file opened
   !     RETCOD - return code, 0 if file opened, else non-zero

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +
   INTEGER, SAVE :: eflg, l64
   INTEGER(KIND=INT32), SAVE :: i1, i64
   INTEGER, DIMENSION(3), SAVE :: ioerr

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(10) :: accd
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(64) :: fln1
   CHARACTER(64) :: flname
   INTEGER :: flnlen, fsclu, i, iflg, irecl, iret, j, len, lsgrp, namlen, prvflg, qflg, redo, &
         & resp, trecl
   CHARACTER(11) :: fmtd
   LOGICAL :: gotnam
   INTEGER(KIND=INT32) :: ios
   CHARACTER(7) :: statd, statf
   CHARACTER(1), DIMENSION(1) :: wldchr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr, strfnd, zcmdon

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA eflg, l64, i1, i64/ -999, 64, 1, 64/

   !  + + + EXTERNALS + + +
   EXTERNAL carvar, chrchr, getfun, ioeset, prntxi, prntxt, qresp, qtstr, recset, wmsgtf, zgtret, &
         & zipc, zmnsst, zmnwld, zstcma

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   fsclu = 2
   redo = 0
   blnk = " "

   !     get unit number
   iflg = 1
   CALL getfun(iflg, Dafl)

   IF (Dafl < 0) THEN
      !       no more unit numbers available
      lsgrp = 10
      CALL prntxt(Mfile, fsclu, lsgrp)
      Dafl = 0
      Retcod = -1
   ELSE
      CALL wmsgtf(Mfile, Sclu, Sgrp, qflg, flname, statf, accd, fmtd, trecl)

      statd = statf
      !       adjust record length if necessary
      CALL recset(trecl, irecl)

      !       copy file name from external routine to local file name
      flnlen = lenstr(l64, Flnext)
      IF (flnlen > 0) THEN
         CALL chrchr(l64, Flnext, fln1)
         CALL carvar(l64, fln1, l64, flname)
         namlen = flnlen
      ELSE
         !         case where name comes from message file
         CALL zipc(l64, blnk, fln1)
         namlen = 0
      END IF
      Loop_1_1: DO

         !         loop back here if need to try another file name
         Retcod = 0
         IF (qflg == 1 .AND. redo/=1 .AND. flnlen == 0) THEN
            !           write question and read response
            len = 64
            CALL zipc(len, blnk, fln1)
            i = 4
            IF (zcmdon(i) == 0) THEN
               !             make 'prev' available
               j = 1
               CALL zstcma(i, j)
               prvflg = 0
            ELSE
               !             'Prev' already available, set flag to not turn it off
               prvflg = 1
            END IF
            CALL qtstr(Mfile, Sclu, Sgrp, len, fln1)
            namlen = lenstr(l64, fln1)
            !           get user exit command value
            CALL zgtret(iret)
            IF (iret == 1) THEN
               !             user selected 'next', update file name
               CALL carvar(l64, fln1, l64, flname)
            ELSE
               !             user selected 'prev', set unit number and RETCOD
               Dafl = 0
               Retcod = -1
            END IF
            IF (prvflg == 0) THEN
               !             'prev' unavailable at start, turn it off at end
               i = 4
               j = 0
               CALL zstcma(i, j)
            END IF
         END IF
         redo = 0

         IF (Retcod == 0) THEN
            IF (namlen == 0) THEN
               !             file name is blanks
               Retcod = -1
               IF (Prtflg/=0) THEN
                  !               write message
                  lsgrp = 28
                  CALL prntxt(MESSFL, fsclu, lsgrp)
               END IF
               IF (Prtflg == 2) THEN
                  !               do you want to use another file? (1=YES,2=NO)
                  lsgrp = 14
                  CALL qresp(MESSFL, fsclu, lsgrp, resp)
                  IF (resp == 1) redo = 2
                  statd = statf
               END IF
            ELSE
               !             check name entered by user
               !             wildcard matching capability added in
               gotnam = .TRUE.
               wldchr(1) = "*"
               IF (strfnd(i64, fln1, i1, wldchr)/=0) THEN
                  !               if (FLNAME .NE. 'ANNIE.LOG') then
                  !               asterik in filename means a wildcard was entered
                  CALL zmnwld(flname, gotnam)
                  !               sooner or later, we need a regular file name, so loop back
                  redo = 2
                  !               but try to keep the menu from being cleared of all that hard work
                  CALL zmnsst
               END IF
               !             try to open file
               IF (accd/="SEQUENTIAL" .AND. gotnam) THEN
                  !               open for direct access files
                  IF (statd == "SCRATCH") THEN
                     OPEN(UNIT = Dafl, ACCESS=accd, STATUS=statd, RECL=irecl, FORM=fmtd, &
                           & IOSTAT=ios)
                  ELSE
                     OPEN(UNIT = Dafl, FILE=flname, ACCESS=accd, STATUS=statd, RECL=irecl, &
                           & FORM=fmtd, IOSTAT=ios)
                  END IF
               ELSE IF (gotnam) THEN
                  !               open for sequential files
                  IF (statd == "SCRATCH") THEN
                     OPEN(UNIT = Dafl, ACCESS=accd, STATUS=statd, FORM=fmtd, IOSTAT=ios)
                  ELSE
                     OPEN(UNIT = Dafl, FILE=flname, ACCESS=accd, STATUS=statd, FORM=fmtd, &
                           & IOSTAT=ios)
                  END IF
               END IF

               IF (ios/=0) THEN
                  !               error occurred during attempt to open file
                  Retcod = ios
                  IF (eflg == -999) THEN
                     !                 set error code numbers for type of machine
                     CALL ioeset(ios, ioerr)
                     eflg = 0
                  END IF

                  !               if external file name passed in (FLNLEN>0)
                  !               don't do QRESPs due to possible recursion
                  IF (ios == ioerr(1) .AND. Prtflg > 0) THEN
                     !                 file exists.
                     IF (Prtflg == 1) THEN
                        !                   just write message
                        lsgrp = 58
                        CALL prntxt(MESSFL, fsclu, lsgrp)
                     ELSE
                        !                   Do you want to write over it? (1=y,2=n)
                        lsgrp = 17
                        CALL qresp(MESSFL, fsclu, lsgrp, resp)
                        IF (resp/=2) THEN
                           statd = "OLD    "
                           redo = 1
                        ELSE
                           !                     Do you want to use another file? (1=YES,2=NO)
                           lsgrp = 14
                           CALL qresp(MESSFL, fsclu, lsgrp, resp)
                           IF (resp == 1) redo = 2
                        END IF
                     END IF

                  ELSE IF (ios == ioerr(2) .AND. Prtflg > 0) THEN
                     !                 File does not exist.
                     IF (Prtflg == 1) THEN
                        !                   just write message
                        lsgrp = 59
                        CALL prntxt(MESSFL, fsclu, lsgrp)
                     ELSE
                        !                   Do you want to try again? (1=Y,2=N)
                        lsgrp = 15
                        CALL qresp(MESSFL, fsclu, lsgrp, resp)
                        IF (resp == 1) redo = 2
                     END IF

                  ELSE IF (ios == ioerr(3) .AND. Prtflg > 0) THEN
                     !                 someone else using file.
                     lsgrp = 4
                     CALL prntxt(MESSFL, fsclu, lsgrp)
                     IF (Prtflg == 2) THEN
                        !                   do you want to use another file? ( 1=YES,2=NO )
                        lsgrp = 14
                        CALL qresp(MESSFL, fsclu, lsgrp, resp)
                        IF (resp == 1) redo = 2
                        statd = statf
                     END IF

                  ELSE IF (Prtflg > 0) THEN
                     !                 no other message written so dump some info.
                     lsgrp = 51
                     CALL prntxi(MESSFL, fsclu, lsgrp, ios)
                  END IF
                  !             end if (ios .ne. 0)
               END IF
               !           end if (namlen .eq. 0)
            END IF
            !         end if (retcod .eq. 0)
         END IF
         IF (redo == 0) THEN

            IF (ios/=0 .OR. namlen == 0) THEN
               !         free up Fortran unit number not used
               iflg = 2
               CALL getfun(iflg, Dafl)
               Dafl = 0
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

      !     end if (dafl .lt. 0)
   END IF

END SUBROUTINE qfopfn


SUBROUTINE zmnwld(Pat, Picked)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT16, &
         INT32
   USE hspf_zcntrl_state
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine puts the names of files matching the wildcard
   !     specification "PAT" into the menu buffer ZMNTXT for display.

   !     The variable PICKED is set to .TRUE. to indicate that a file
   !     name has been picked from the display, and is being returned
   !     in PAT.  PICKED is set to .FALSE. if no file was chosen from
   !     those displayed, and in this case, PAT is undefined.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(INOUT) :: Pat
   LOGICAL, INTENT(OUT) :: Picked

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PAT    - Wildcard pattern to be matched
   !     PICKED - Was file choosen from the list presented (True) or not (False)

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER(KIND=INT16), DIMENSION(5), SAVE :: tab
   INTEGER(KIND=INT16), SAVE :: tabcnt

   !  + + + LOCAL VARIABLES + + +
   !     TABCNT = the number of columns in the file name display
   !     TAB    = an array of the starting positions of display columns
   !     FILECT = the total number of files matched and displayed.

   INTEGER(KIND=INT16) :: attr, err, fdate, ftime, i, itab, longno, olines, pos
   INTEGER(KIND=INT32) :: filect, fnspac, fsize, i78, length, maxlen, remain
   LOGICAL :: more, room

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: lenstr

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA tabcnt, tab/5, 4, 19, 34, 49, 64/
   ! 4 columns      DATA TABCNT,TAB /4,2,21,40,59/
   ! 3 columns      DATA TABCNT,TAB /3,2,27,54/

   !  + + + EXTERNALS + + +
   EXTERNAL gt1st, gtnxt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i78 = 78
   itab = 1
   pos = tab(itab)
   remain = 80 - pos
   maxlen = 64
   attr = 3
   Picked = .FALSE.
   filect = 0
   longno = 1
   fnspac = tab(2) - tab(1) - 1

   IF (ZWldfl == 0) THEN
      !     flag says ZWLDMN wasn't called (until now) since screen was cleared
      olines = 0
      ZWldfl = 1
   ELSE
      olines = INT(ZWldli, KIND=KIND(olines))
   END IF
   ZWldli = ZMnnli
   !     ZWLDLI+2 must be .le. the dimension of ZMNTXT initially for ROOM eq true
   room = .TRUE.
   IF (ZWldli + 2 > MXSCBF) room = .FALSE.
   IF (room) THEN
      CALL gt1st(Pat, attr, ftime, fdate, fsize, err)
      IF (err/=0) THEN
         !         error code is much more explicit under DOS
         ZWldli = ZWldli + 2
         ZMntxt(ZWldli) = "   No matching files found!"
         ZMnlen(ZWldli) = lenstr(i78, ZMntxt(ZWldli))
         more = .FALSE.
      ELSE
         filect = filect + 1
         ZWldli = ZWldli + 2
         length = lenstr(maxlen, Pat)
         ZMntxt(ZWldli)(pos:) = Pat
         IF (length >= fnspac) longno = 2
         Loop_1_1: DO i = itab, tabcnt
            IF (pos + length < tab(itab)) EXIT Loop_1_1
            itab = INT(itab + 1, KIND=KIND(itab))
         END DO Loop_1_1
         more = .TRUE.
      END IF
   END IF

   !     ROOM tells if there is enough room in the ZMNTXT buffer to put another
   !     file name, MORE tells whether there is another file name to insert.
   !     Read as "while (room and more) do"
   DO WHILE (.NOT.(.NOT.room .OR. .NOT.more))
      CALL gtnxt(Pat, attr, ftime, fdate, fsize, err)
      IF (err/=0) THEN
         ZMnlen(ZWldli) = lenstr(i78, ZMntxt(ZWldli))
         more = .FALSE.
      ELSE
         !         we have another file name to display
         IF (itab > tabcnt) THEN
            ZMnlen(ZWldli) = lenstr(i78, ZMntxt(ZWldli))
            IF (ZWldli < MXSCBF) THEN
               ZWldli = ZWldli + 1
               itab = 1
               longno = 1
            ELSE
               room = .FALSE.
            END IF
         END IF
         pos = tab(itab)
         remain = 80 - pos
         length = lenstr(maxlen, Pat)
         IF (length > remain) THEN
            ZMnlen(ZWldli) = lenstr(i78, ZMntxt(ZWldli))
            IF (ZWldli < MXSCBF) THEN
               ZWldli = ZWldli + 1
               itab = 1
               longno = 1
               pos = tab(itab)
               remain = 80 - pos
            ELSE
               room = .FALSE.
            END IF
         END IF
         IF (room) THEN
            ZMntxt(ZWldli)(pos:) = Pat
            filect = filect + 1
            IF (length >= fnspac) longno = INT(longno + 1, KIND=KIND(longno))
            Loop_2_2: DO i = itab, tabcnt
               IF (pos + length < tab(itab)) EXIT Loop_2_2
               itab = INT(itab + 1, KIND=KIND(itab))
            END DO Loop_2_2
         END IF

      END IF
   END DO

   !     this loop clears junk from later lines that are no longer in use
   IF (olines > ZWldli) THEN
      DO i = INT(ZWldli + 1, KIND=KIND(i)), INT(olines, KIND=KIND(i))
         ZMntxt(i) = " "
         ZMnlen(i) = 0
      END DO
   END IF

   !     we've got to lie about ZMNNLI for a second, so that the text from the
   !     SEQ file is placed as before, and not after the previously placed text.
   ZMnnli = 0

END SUBROUTINE zmnwld


SUBROUTINE qfclos(Fil, Delfg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine closes a file.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Fil
   INTEGER, INTENT(INOUT) :: Delfg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FIL    - Fortran unit number of file to be closed
   !     DELFG  - 0 to keep the file, 1 to delete the file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getfun

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Delfg == 0) CLOSE(Fil, ERR=100)
   IF (Delfg == 1) CLOSE(Fil, STATUS="DELETE", ERR=100)
   flg = 2
   CALL getfun(flg, Fil)
   RETURN

   100 Delfg = 2

END SUBROUTINE qfclos


SUBROUTINE qfstat(Funit, Fname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     routine to return a file name if the file is open
   !     or blanks if it is not open

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Funit
   CHARACTER(1), INTENT(OUT), DIMENSION(64) :: Fname

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FUNIT - unit number of file being inquired
   !     FNAME - name of file being inquired

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(64) :: flname
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   flname = " "
   INQUIRE(UNIT = Funit, NAME=flname, ERR=100)
   100 READ(flname, 99001)(Fname(i), i = 1, 64)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(64A1)

END SUBROUTINE qfstat


SUBROUTINE getfun(Oorc, Iun)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     This routine gets a Fortran unit number that is not being used
   !     or frees up the Fortran unit number for a file just closed.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Oorc
   INTEGER, INTENT(INOUT) :: Iun

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OORC   - 1= open file, 2= close file
   !     IUN    - Fortran unit number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: ibeg
   INTEGER, DIMENSION(20), SAVE :: idx

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: icnt, iflg, ind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA idx/20*0/, ibeg/ -999/

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (ibeg == -999) THEN
      !       first time through, get starting unit number
      ind = 14
      CALL anprgt(ind, ibeg)
   END IF

   IF (Oorc == 1) THEN
      !       find next unit number for OPEN
      icnt = 0
      iflg = 0
      Loop_1_1: DO
         icnt = icnt + 1
         IF (idx(icnt) == 0) iflg = 1
         IF (icnt >= 20 .OR. iflg/=0) THEN

            IF (iflg == 0) THEN
               !         no more available, max reached
               Iun = -99
            ELSE
               !         all ok
               Iun = ibeg + icnt
               idx(icnt) = 1
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1

   ELSE IF (Oorc == 2) THEN
      !       free up unit number
      icnt = Iun - ibeg
      IF (icnt <= 20 .AND. icnt >= 1) idx(icnt) = 0

   ELSE
      !       bad code flag
      Iun = -99
   END IF

END SUBROUTINE getfun


SUBROUTINE ioeset(Ios, Ioerr)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Sets I/O error values for type of machine being used.  If computer
   !     type is PC, IOS converted as necessary for Lahey compiler.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Ios
   INTEGER, INTENT(OUT), DIMENSION(3) :: Ioerr

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IOS    - IOSTAT error from OPEN statement
   !     IOERR  - (1)- opening new file but file exists
   !              (2)- opening old file but it does not exist
   !              (3)- file in use

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cmptyp, prmind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     get computer type
   prmind = 1
   CALL anprgt(prmind, cmptyp)

   IF (cmptyp == 1) THEN
      !       pc--Lahey compiler
      Ioerr(1) = 70
      Ioerr(2) = 71
      Ioerr(3) = 52
      !       convert Lahey IOSET 16-bit machine words to base 10
      Ios = mod(Ios, 256)
   ELSE IF (cmptyp == 2) THEN
      !       prime
      Ioerr(1) = 18
      Ioerr(2) = 15
      Ioerr(3) = 5
   ELSE IF (cmptyp == 3) THEN
      !       vax
      Ioerr(1) = 30
      Ioerr(2) = 29
      !       no file sharing errors will occur on vax
      Ioerr(3) = 0
   ELSE IF (cmptyp == 4) THEN
      !       sun
      Ioerr(1) = 117
      Ioerr(2) = 118
      !       no file sharing errors will occur on sun
      Ioerr(3) = 0
   ELSE IF (cmptyp == 5) THEN
      !       dg AViiON--Green Hills compiler
      Ioerr(1) = 204
      Ioerr(2) = 2
      !       no file sharing errors will occur on dg
      Ioerr(3) = 0
   END IF

END SUBROUTINE ioeset


SUBROUTINE recset(Irecl, Orecl)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     determine the record length for an OPEN statement depending
   !     on the computer type

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Irecl
   INTEGER, INTENT(OUT) :: Orecl

   !  + + + ARGUMENT DEFINITIONS + + +
   !     IRECL - input record length
   !     ORECL - output record length

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: cmptyp, rectyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: prmind

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cmptyp, rectyp/0, 0/

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (rectyp == 0) THEN
      !       determine record type
      prmind = 15
      CALL anprgt(prmind, rectyp)
   END IF

   IF (rectyp == 4) THEN
      IF (cmptyp == 0) THEN
         !         determine computer type
         prmind = 1
         CALL anprgt(prmind, cmptyp)
      END IF
   END IF
   !     set RECTYP depending on computer type or RECTYP
   IF (cmptyp == 1 .OR. rectyp == 3) THEN
      !       pc or byte
      Orecl = 2 * Irecl
   ELSE IF (cmptyp == 2 .OR. rectyp == 2) THEN
      !       prime or half word
      Orecl = Irecl
   ELSE IF (cmptyp == 3 .OR. rectyp == 1) THEN
      !       vax or word
      Orecl = Irecl / 2
   ELSE
      Orecl = Irecl
   END IF

END SUBROUTINE recset


SUBROUTINE ckname(Path, Filnam, Rwflg, Funit)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check a file name for validity, and open the file if valid.
   !     Returns 0 for the file unit number if the file is not valid.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(20), INTENT(IN) :: Path
   CHARACTER(64), INTENT(IN) :: Filnam
   INTEGER, INTENT(IN) :: Rwflg
   INTEGER, INTENT(OUT) :: Funit

   !  + + + ARGUMENT DEFINITIONS + + +
   !     PATH   - screen name path
   !     FILNAM - file name
   !     RWFLG  - read/write flag, 1 - read, 2 - write
   !     FUNIT  - file unit number, 0 if file name not valid

   !  + + + PARAMETERS + + +

   !  + + + COMMON BLOCKS + + +
   INCLUDE 'PMESFL.INC'

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   LOGICAL :: flexst
   INTEGER :: i, i0, i1, i2, ioerr, msgfg, resp, sclu, sgrp
   CHARACTER(28) :: scname

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL getfun, prntxi, prntxt, qfclos, qresp, zwnset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i2 = 2
   sclu = 2
   msgfg = 0

   i = zlntxt(Path)
   scname = Path(1:i) // " Problem"

   ioerr = 0
   IF (Filnam == " ") THEN
      !       file name is blanks
      CALL zwnset(scname)
      sgrp = 28
      CALL prntxt(MESSFL, sclu, sgrp)
      Funit = 0
      ioerr = 1
      msgfg = 1
   END IF

   IF (ioerr == 0) THEN
      !       check if file exists w/ same name as FILNAM
      INQUIRE(FILE=Filnam, EXIST=flexst, IOSTAT=ioerr)
      IF (ioerr/=0) THEN
         !         error occurred during INQUIRE
         CALL zwnset(scname)
         sgrp = 51
         CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         Funit = 0
         msgfg = 1
      END IF
   END IF
   IF (ioerr == 0) THEN
      !       ok so far, get unit number to work with
      CALL getfun(i1, Funit)
      IF (flexst) THEN
         !         file exists w/ same name
         IF (Rwflg == 1) THEN
            !           reading file, open as old
            OPEN(UNIT = Funit, FILE=Filnam, STATUS="OLD", IOSTAT=ioerr)
         ELSE
            !           writing to existing file, want to overwrite
            CALL zwnset(scname)
            sgrp = 17
            CALL qresp(MESSFL, sclu, sgrp, resp)
            IF (resp == 1) THEN
               !             user wants to overwrite
               OPEN(UNIT = Funit, FILE=Filnam, IOSTAT=ioerr)
            ELSE
               !             user does not want to overwrite, don't open file
               ioerr = 1
               msgfg = 1
            END IF
         END IF
         !         file does not exist
      ELSE IF (Rwflg == 1) THEN
         !           trying to open a file for reading, but does not exist
         CALL zwnset(scname)
         sgrp = 59
         CALL prntxt(MESSFL, sclu, sgrp)
         ioerr = 2
         msgfg = 1
      ELSE
         !           try to open file for writing
         OPEN(UNIT = Funit, FILE=Filnam, IOSTAT=ioerr)
      END IF
      IF (ioerr/=0) THEN
         !         problem opening file
         IF (msgfg == 0) THEN
            !           need a problem message
            CALL zwnset(scname)
            sgrp = 51
            CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         END IF
         CALL getfun(i2, Funit)
         Funit = 0
      ELSE IF (Rwflg == 2) THEN
         !         check for write access
         WRITE(Funit, *, ERR=20, IOSTAT=ioerr) i1
         BACKSPACE(Funit)
         RETURN
         !           get here on write error
         20 CALL zwnset(scname)
         sgrp = 27
         CALL prntxi(MESSFL, sclu, sgrp, ioerr)
         CALL qfclos(Funit, i0)
         Funit = 0
      END IF
   END IF

END SUBROUTINE ckname


SUBROUTINE qfdprs(Istr, Wrkdir, Ifname)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Parse the file name and/or directory from an input string.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(*), INTENT(IN) :: Istr
   CHARACTER(*), INTENT(OUT) :: Wrkdir
   CHARACTER(*), INTENT(OUT) :: Ifname

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ISTR   - input string being parsed
   !     WRKDIR - working directory
   !     IFNAME - file name

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: cmptyp, ilen, iprm, n
   CHARACTER(1) :: dirchr

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: zlntxt

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL anprgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     init file name and working directory
   Ifname = " "
   Wrkdir = " "

   !     determine directory indicator based on machine type
   iprm = 1
   CALL anprgt(iprm, cmptyp)
   IF (cmptyp == 1) THEN
      !       pc, use \
      dirchr = char(92)
   ELSE IF (cmptyp == 2) THEN
      !       prime, use >
      dirchr = char(62)
   ELSE IF (cmptyp == 3) THEN
      !       vax, use ]
      dirchr = char(93)
   ELSE IF (cmptyp >= 4) THEN
      !       unix, use /
      dirchr = char(47)
   END IF

   ilen = zlntxt(Istr)
   IF (ilen > 0) THEN
      n = ilen + 1
      Loop_1_1: DO
         n = n - 1
         IF (Istr(n:n) == dirchr .OR. n <= 1) THEN
            IF (Istr(n:n) == dirchr) THEN
               !         directory indicator found, set working directory and file name
               Wrkdir = Istr(1:n)
               Ifname = Istr(n + 1:)
            ELSE
               !         no directory indicator found, just set file name
               Ifname = Istr(1:ilen)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE qfdprs
