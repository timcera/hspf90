!

SUBROUTINE delscn(Messfl, Cscen)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   CHARACTER(8), INTENT(IN) :: Cscen
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: ccon, cloc
   INTEGER :: i0, i1
   EXTERNAL tsdscl, tsdsmd, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     batch routine to delete specified scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     CSCEN  - name of scenario to delete

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     mark all assoc. data sets for delete
   cloc = "        "
   ccon = "        "
   CALL tsespc(Cscen, cloc, ccon)
   CALL tsdsmd
   !     check data sets, delete if needed
   CALL tsdscl(Messfl, i0, i1)

END SUBROUTINE delscn


SUBROUTINE copscn(Cascen, Cnscen, Dsnid, Relabs)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Cascen
   CHARACTER(8) :: Cnscen
   INTEGER, INTENT(IN) :: Dsnid
   INTEGER, INTENT(IN) :: Relabs
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: cblnk, ccon, cloc, ctscon, ctsloc
   INTEGER :: i, i1, i3, j, newid
   EXTERNAL newdsn, newfil, tsdsm, tsdsma, tsdssc, tsespc, tsretn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     batch routine to copy specified scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     DSNID  - starting data set number id
   !     RELABS - relative or absolute numbering from starting dsn id
   !     CASCEN - name of active scenario
   !     CNSCEN - name of new scenario

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i3 = 3

   !     find first data set in copied scenario
   ccon = "        "
   cloc = "        "
   i = 0
   Loop_1_1: DO
      !       look for data set meeting specs
      i = i + 1
      CALL tsespc(Cascen, cloc, ccon)
      CALL tsdsm(i)
      IF (i > 0) THEN
         !         found a data set that needs to be replicated
         cblnk = " "
         CALL tsretn(i, cblnk, ctsloc, ctscon)
         CALL tsespc(Cnscen, ctsloc, ctscon)
         !         figure out where to put this new data set
         IF (Relabs == 0) THEN
            !           relative numbering
            newid = i + Dsnid
         ELSE
            !           absolute numbering
            newid = Dsnid
         END IF
         !           force no use of dsn 1
         IF (newid < 2) newid = 2
         !         create this data set
         CALL tsdsma(newid, j)
         !         set scenario loc const names in directory
         CALL tsdssc(i, j, Cnscen)
         !         change dsn in uci file memory
         CALL newdsn(i3, i1, i, j)
      END IF
      IF (j <= 0 .OR. i <= 0) THEN
         !     change file names in uci file memory
         CALL newfil(Cascen, Cnscen)
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE copscn


SUBROUTINE newdsn(Xtscod, Wdmid, Old, New)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Xtscod
   INTEGER, INTENT(IN) :: Wdmid
   INTEGER :: Old
   INTEGER :: New
   !
   ! Local variable declarations
   !
   CHARACTER(4) :: ctmp, newwdi, oldwdi
   INTEGER :: erec, i0, i1, id, itmp, j, key, newd, oldd, srec
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, repuci, wid2ua
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     swap an old data set number for a new data set number for a
   !     new scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     XTSCOD - which ts block to look in (3-ext targets)
   !     WDMID  - wdm id of new dsn
   !     OLD    - original data set number
   !     NEW    - copy's data set number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     convert this dsnid to a wdm id and dsn
   CALL wid2ua(i0, Old, j, oldd, oldwdi)
   CALL wid2ua(i0, New, j, newd, newwdi)
   IF (Wdmid == 1) THEN
      newwdi = "WDM1"
   ELSE IF (Wdmid == 2) THEN
      newwdi = "WDM2"
   ELSE IF (Wdmid == 3) THEN
      newwdi = "WDM3"
   ELSE IF (Wdmid == 4) THEN
      newwdi = "WDM4"
   END IF

   IF (Xtscod == 3) THEN
      !       look in external targets records
      id = 8
      CALL getse(id, i1, srec, erec)
      IF (srec/=0) THEN
         !         some records exist in this table
         key = srec
         CALL getuci(i0, key, ucibf)
         Loop_1_1: DO
            READ(ucibf(44:47), 99002) ctmp
            99002 FORMAT(a4)
            !             update this to new mult wdm
            IF (ctmp == "WDM ") ctmp = "WDM1"
            READ(ucibf(50:53), 99001) itmp

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(i4)
            !           see if this dsn is the one we want
            IF (itmp == oldd .AND. ctmp == newwdi) THEN
               !             yes it is, replace it
               itmp = newd
               ctmp = newwdi
               WRITE(ucibf(50:53), 99003) itmp

               !     + + + OUTPUT FORMATS + + +
               99003 FORMAT(i4)
               WRITE(ucibf(44:47), 99004) ctmp
               99004 FORMAT(a4)
               CALL repuci(key, ucibf)
            END IF
            CALL getuci(i0, key, ucibf)
            IF (key == erec) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE newdsn


SUBROUTINE newfil(Cold, Cbas)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(8) :: Cold
   CHARACTER(8) :: Cbas
   !
   ! Local variable declarations
   !
   CHARACTER(12) :: acc, stat
   CHARACTER(1), DIMENSION(8) :: cbas1, cold1
   INTEGER :: erec, i, i0, i1, i64, i8, i80, id, islash, itmp, iunit, j, k, key, l, rcl, ret, srec
   CHARACTER(64) :: filnam
   CHARACTER(1), DIMENSION(64) :: filnm1
   CHARACTER(30) :: frm
   LOGICAL :: iopen
   INTEGER, EXTERNAL :: lenstr, strfnd
   CHARACTER(80) :: tmpbf, ucibf
   EXTERNAL cvarar, filopn, getse, getuci, qupcas, repfil, repuci, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     swap an old file name for a new file name for a new scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CBAS   - base name to be included in new file names
   !     COLD   - old base name from previous scenario

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i8 = 8
   i0 = 0
   i1 = 1
   i64 = 64
   i80 = 80
   id = 12
   CALL getse(id, i1, srec, erec)
   IF (srec/=0) THEN
      !       some records exist in files block
      key = srec
      CALL getuci(i0, key, ucibf)
      Loop_1_1: DO
         IF (ucibf(1:6) == "MESSU " .OR. ucibf(1:6) == "      ") THEN
            !           see if file is open
            filnam = ucibf(17:78)
            INQUIRE(FILE=filnam, OPENED=iopen)
            IF (iopen) THEN
               !             close old file
               READ(ucibf(11:13), 99001) iunit
               CLOSE(iunit)
            END IF
            !           replace file name
            CALL cvarar(i8, Cold, i8, cold1)
            CALL qupcas(i8, cold1)
            CALL cvarar(i8, Cbas, i8, cbas1)
            CALL qupcas(i8, cbas1)
            CALL zipc(i64, " ", filnm1)
            CALL cvarar(i64, filnam, i64, filnm1)
            CALL qupcas(i64, filnm1)
            l = lenstr(i8, cold1)
            itmp = strfnd(i64, filnm1, l, cold1)
            j = lenstr(i64, filnm1)
            islash = 0
            DO i = 1, j
               !             check for a path in the name
               IF (filnm1(i) == "\\") islash = i
            END DO
            IF ((itmp > 0 .AND. islash > 0 .AND. itmp > islash) .OR. (itmp > 0 .AND. islash == 0)) &
                  THEN
               !             found the old name in this string, replace it
               j = lenstr(i8, cbas1)
               tmpbf = ucibf(1:15 + itmp) // Cbas(1:j) // ucibf(itmp + l + 16:80)
            ELSE
               !             just add the new scen name
               k = lenstr(i8, cbas1)
               IF (islash == 0) THEN
                  !               no path
                  tmpbf = ucibf(1:16) // Cbas(1:k) // "." // filnam(1:j)
               ELSE
                  !               have a path name, insert after slash
                  tmpbf = ucibf(1:16) // filnam(1:islash) // Cbas(1:k) // "." // filnam(islash + 1:&
                        j)
               END IF
            END IF
            CALL repuci(key, tmpbf)
            !           also need to replace in hspf files common block
            CALL repfil(filnam, tmpbf(17:80))
            !           try to open with new name
            filnam = tmpbf(17:78)
            INQUIRE(FILE=filnam, OPENED=iopen)
            IF (iopen) THEN
               !             already open
               WRITE(99, *) "newfil, already open ", filnam
            ELSE
               READ(ucibf(11:13), 99001) iunit
               acc = "SEQUENTIAL"
               frm = "FORMATTED"
               rcl = 132
               stat = "UNKNOWN"
               CALL filopn(acc, frm, rcl, stat, iunit, filnam, ret)
               WRITE(99, *) "newfil, opening ", filnam, ret, iunit
            END IF
         END IF
         CALL getuci(i0, key, ucibf)
         IF (key == erec) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(i3)

END SUBROUTINE newfil


SUBROUTINE filset(Messfl, Ucifl, Wdmsfl, Files, Ecount, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Ucifl
   INTEGER :: Wdmsfl
   INTEGER, INTENT(INOUT), DIMENSION(15) :: Files
   INTEGER :: Ecount
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: chstr
   CHARACTER(1), DIMENSION(20) :: chstr1
   INTEGER :: clen, cont, i, i0, i1, initfg, kcnt, msgfl, sclu, sgrp
   LOGICAL :: iopen
   INTEGER, DIMENSION(1) :: kwddim, kwdtyp
   CHARACTER(1), DIMENSION(12) :: kwdlib
   EXTERNAL dmpkey, filblk, keyuci, qfclos, uciinp, wch2ud, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set up uci and associated files for activating a scenario

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     UCIFL  - Fortran unit number for UCI file, neg to not open files
   !     RETCOD - return code, -1 - not a HSPF UCI file, -2 problem with parms
   !     WDMSFL - wdm file unit number
   !     FILES  - array of hspf file unit numbers
   !     ECOUNT - count of errors from files block

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   !     if any files are already open, close them
   DO i = 1, 10
      !       don't do for wdm file
      IF (Files(i)/=0) THEN
         !         already open, close and set to zero
         INQUIRE(UNIT = Files(i), OPENED=iopen)
         IF (iopen) CLOSE(UNIT = Files(i))
         Files(i) = 0
      END IF
   END DO
   !     use hspf msg file
   Files(15) = Messfl
   !     process files block in input file
   CALL filblk(Ucifl, Files, Retcod)
   WRITE(99, *) "FILBLK RETCOD", Retcod
   !     back to beginning of input file
   REWIND(abs(Ucifl))
   !       dont do files block
   IF (Ucifl < 0) Retcod = 0

   Ecount = 0
   IF (Retcod == 0) THEN
      !       file block processed without error
      !       read users uci file into memory
      msgfl = Files(1)
      CALL uciinp(abs(Ucifl), Messfl, msgfl)
      !       close UCI file
      i = 0
      CALL qfclos(abs(Ucifl), i)
      !       get major keywords (RUN)
      sclu = 201
      sgrp = 21
      initfg = 1
      clen = 20
      CALL wmsgtt(Messfl, sclu, sgrp, initfg, clen, chstr1, cont)
      READ(chstr, 99001) kwdlib, kwddim, kwdtyp

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(12A1, 2I4)
      !       look for major keywords
      clen = 4
      CALL keyuci(i1, clen, i0, i0, i1, kwdlib, kwddim, kwdtyp, Ecount, kcnt)
      CALL dmpkey
   END IF

END SUBROUTINE filset


SUBROUTINE ucisav(Outfl)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Outfl
   !
   ! Local variable declarations
   !
   INTEGER :: indent, ltyprc, nrec
   CHARACTER(132) :: longbf
   CHARACTER(80) :: ucibuf
   EXTERNAL getind, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Write out a UCI file to disk with no screen interaction

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OUTFL  - Fortran unit number for output UCI file

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   ltyprc = -2
   nrec = 1
   Loop_1_1: DO
      CALL getuci(ltyprc, nrec, ucibuf)
      CALL getind(nrec, indent)
      IF (indent <= 0) THEN
         !         no indent - write uci buffer as stored
         WRITE(Outfl, 99001) ucibuf
      ELSE
         !         add indent first
         longbf = " "
         WRITE(longbf(indent + 1:indent + 80), 99001) ucibuf
         WRITE(Outfl, 99002) longbf
         99002 FORMAT(a132)
      END IF
      IF (nrec <= 0) EXIT Loop_1_1
   END DO Loop_1_1

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(a80)

END SUBROUTINE ucisav


SUBROUTINE gtnxkw(Messfl, Init, Id, Ckwd, Kwdfg, Contfg, Retid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Init
   INTEGER, INTENT(IN) :: Id
   CHARACTER(12) :: Ckwd
   INTEGER, INTENT(OUT) :: Kwdfg
   INTEGER :: Contfg
   INTEGER :: Retid
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: chstr
   CHARACTER(1), DIMENSION(80) :: chstr1
   INTEGER :: clen, erec, i1, idno, itemp, j, kwddim, kwdtyp, lkwds, retcod, sclu, sgrp, srec
   INTEGER, SAVE :: iop
   CHARACTER(1), DIMENSION(12) :: kwdlib
   INTEGER, DIMENSION(3) :: tbinfo
   EXTERNAL carvar, getse, gmtbno, wmsgtt, wmsgtv
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get next keyword and check for keyword's existance in uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - hspf message file unit number
   !     INIT   - init flag, 1-get first keyword
   !     ID     - id to look for, 0-run keywords, 121to129- operation keywords
   !              -1-current parm 2 columns
   !     KWDFG  - keyword exist flag, 1-yes
   !     CKWD   - keyword name
   !     CONTFG - continue flag, 1-there is more to read
   !     RETID  - return id number, 2-global, 121-perlnd, 1001-perlnd activity

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr1, chstr)

   !     + + + SAVES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   Ckwd = " "

   IF (Id >= 0) THEN
      !       keywords from hspfmsg.wdm file
      IF (Id == 0) THEN
         !         run block keyword info
         sclu = 201
         sgrp = 22
      ELSE IF (Id < 1000) THEN
         !         operation type block keyword info or timser groups
         sclu = Id
         sgrp = 1
      ELSE
         sgrp = mod(Id, 1000)
         sclu = (Id - sgrp) / 1000
         !         write(*,*) ID,SGRP,SCLU
      END IF

      !         initialize count of operation keywords
      IF (Init == 1) iop = 0

      clen = 80
      lkwds = 12

      CALL wmsgtt(Messfl, sclu, sgrp, Init, clen, chstr1, Contfg)
      IF (Id == 0) THEN
         !         getting run block keywords
         READ(chstr, 99001)(kwdlib(j), j = 1, lkwds), kwddim, kwdtyp

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(12A1, 2I4)
         IF (kwdtyp == 100) THEN
            !           operation type keyword
            iop = iop + 1
            idno = (iop * 1000) + 1
            CALL getse(idno, i1, srec, erec)
            Retid = 120 + iop
         ELSE
            !           non-operation type keyword
            CALL getse(kwdtyp, i1, srec, erec)
            Retid = kwdtyp
         END IF
      ELSE IF (Id < 140) THEN
         !         operation type keywords
         iop = iop + 1
         READ(chstr, 99002) itemp, (kwdlib(j), j = 1, lkwds)
         99002 FORMAT(i3, 5X, 12A1)
         Retid = ((Id - 120) * 1000) + iop
         CALL getse(Retid, i1, srec, erec)
         !           this is 'end' operation or 'aaaaaaaaa'
         IF (itemp == 0) Retid = 0
      ELSE IF (sclu < 150) THEN
         !         valid timser stuff
         READ(chstr, 99003)(kwdlib(j), j = 1, 6), Retid
         99003 FORMAT(6A1, i4)
         lkwds = 6
      END IF
      !       return name of keyword
      CALL carvar(lkwds, kwdlib, lkwds, Ckwd)
      IF (srec > 0) THEN
         !         this keyword exists
         Kwdfg = 1
      ELSE
         !         this keyword does not appear in this uci file
         Kwdfg = 0
      END IF
   ELSE IF (Id > -100) THEN
      !       keyword from current parm 2 screen
      j = abs(Id) + 1
      CALL wmsgtv(j, Init, chstr1, retcod)
      IF (retcod == 0) THEN
         !         more
         Contfg = 1
      ELSE
         !         done
         Contfg = 0
      END IF
      j = 12
      CALL carvar(j, chstr1, j, Ckwd)
      Kwdfg = 1
      Retid = -1
   ELSE
      IF (Id == -102) THEN
         !         ftables
         j = 4
      ELSE
         !         mass link
         j = 11
      END IF
      CALL gmtbno(j, Init, tbinfo)
      WRITE(Ckwd, *) tbinfo(1)
      Retid = tbinfo(2) * 10000 + tbinfo(3)
      !       WRITE(*,*) 'GTNXKW',CKWD,RETID,TBINFO
      IF (tbinfo(1) == 0) THEN
         !         all done
         Contfg = 0
      ELSE
         !         more
         Contfg = 1
      END IF
   END IF
   !     IF (ID > 140) WRITE(*,*) CKWD

END SUBROUTINE gtnxkw


SUBROUTINE estadd(Messfl, Tclu, Tgrp, Kgrp, Operno, Addofg, Srec, Erec)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Tclu
   INTEGER :: Tgrp
   INTEGER, INTENT(IN) :: Kgrp
   INTEGER :: Operno
   INTEGER, INTENT(IN) :: Addofg
   INTEGER, INTENT(INOUT) :: Srec
   INTEGER, INTENT(INOUT) :: Erec
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(30) :: apos, flen, idef, imax, imin, scol
   CHARACTER(1) :: blnk
   CHARACTER(1), DIMENSION(3), SAVE :: cblnk, cstr
   INTEGER :: cont, i, i0, i1, i12, i3, i78, idno, im1, initfg, ipos, irpt, ith, j, key, lgrp, &
         & nflds, nmhdrw, numrec, olen, opid, retcod, sgrp
   CHARACTER(1), DIMENSION(30) :: ftyp
   CHARACTER(1), DIMENSION(2) :: hbext
   CHARACTER(1), DIMENSION(78, 5) :: hdrbuf
   CHARACTER(1), DIMENSION(80) :: obuf1
   REAL, DIMENSION(30) :: rdef, rmax, rmin
   INTEGER, EXTERNAL :: strfnd
   CHARACTER(1), DIMENSION(12) :: tnmbuf
   CHARACTER(80) :: ucibf
   EXTERNAL chrchr, chrins, getnxt, getse, getuci, putkwd, putuci, wmsgtt, wmsgtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add specified table to the uci file in memory

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     TCLU   - cluster number of table
   !     TGRP   - group number of table
   !     KGRP   - sequential table number
   !     OPERNO - operation number
   !     SREC   - starting record number
   !     EREC   - ending record number
   !     ADDOFG - flag indicating to add operations to this table

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA cstr/"*", "*", "*"/
   DATA cblnk/" ", " ", " "/

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   im1 = -1
   i1 = 1
   i3 = 3
   i12 = 12
   i78 = 78
   blnk = " "

   Srec = 0
   IF (Kgrp > 1) THEN
      !       figure out where to put it
      lgrp = Kgrp + 1
      Loop_1_1: DO
         IF (lgrp > 1) THEN
            lgrp = lgrp - 1
            idno = (Operno * 1000) + lgrp
            IF (Addofg < 0) THEN
               !             want the nth table
               i = -1 * Addofg
            ELSE
               i = 1
            END IF
            CALL getse(idno, i, Srec, Erec)
         END IF
         IF (Srec/=0 .OR. lgrp <= 1) EXIT Loop_1_1
      END DO Loop_1_1
   END IF
   IF (Srec == 0) THEN
      !       no other tables exist in this block, or this is the first
      !       want to put after start of main block header
      idno = 100
      ith = Tclu - 120
      !       see how many operations exist before this one
      irpt = 0
      DO i = 1, ith
         CALL getse(idno, i, Srec, Erec)
         !           this operation exists
         IF (Srec > 0) irpt = irpt + 1
      END DO
      !         make call with irpt equals 1 to flag problem
      IF (irpt == 0) irpt = 1
      !       now irpt contains the occurance number of an operation
      CALL getse(idno, irpt, Srec, Erec)
      Erec = Srec
   END IF
   !     need to start this table after erec
   idno = (Operno * 1000) + Kgrp

   !     get this table header
   sgrp = 1
   initfg = 1
   numrec = 0
   Loop_1_2: DO
      olen = 80
      CALL wmsgtt(Messfl, Tclu, sgrp, initfg, olen, obuf1, cont)
      numrec = numrec + 1
      initfg = 0
      !       loop back if more
      IF (cont/=1 .OR. numrec >= Kgrp) THEN
         CALL chrchr(i12, obuf1(9), tnmbuf)

         !     put table header
         WRITE(ucibf, 99002)(tnmbuf(i), i = 1, 12)
         99002 FORMAT(2X, 12A1)
         key = Erec
         CALL putuci(ucibf, i0, key)
         !     get next record number
         CALL getuci(i0, key, ucibf)
         Srec = key

         !     put header lines for this table
         !     get this tables format info
         CALL wmsgtx(Messfl, Tclu, Tgrp, nflds, scol, flen, ftyp, apos, imin, imax, idef, rmin, &
               & rmax, rdef, nmhdrw, hdrbuf, retcod)
         DO i = 1, nmhdrw
            IF (flen(1) == 4) THEN
               !         insert 2 blanks in header lines to restore to original
               j = 1
               hbext(1) = hdrbuf(77, i)
               hbext(2) = hdrbuf(78, i)
               CALL chrins(i78, j, blnk, hdrbuf(1, i))
               CALL chrins(i78, j, blnk, hdrbuf(1, i))
            ELSE
               hbext(1) = blnk
               hbext(2) = blnk
            END IF
            IF (strfnd(i78, hdrbuf(1, i), i3, cstr) == 0) THEN
               !         no comment string found, add one
               ipos = strfnd(i78, hdrbuf(1, i), i3, cblnk)
               !           no space, try first pos
               IF (ipos == 0) ipos = 1
               CALL chrchr(i3, cstr, hdrbuf(ipos, i))
            END IF
            WRITE(ucibf, 99001)(hdrbuf(j, i), j = 1, 78), hbext

            !     + + + OUTPUT FORMATS + + +
            99001 FORMAT(80A1)
            CALL putuci(ucibf, im1, key)
            !       get next record number
            CALL getuci(im1, key, ucibf)
         END DO

         !     put a line for each operation
         opid = 0
         CALL getnxt(Operno, opid)
         DO
            !       put operation id line to uci file in memory
            WRITE(ucibf, 99004) opid
            99004 FORMAT(i5, 75X)
            CALL putuci(ucibf, i0, key)
            !       get next record number
            CALL getuci(i0, key, ucibf)
            !       get next operation id
            CALL getnxt(Operno, opid)
            !         do not want to add each operation here
            IF (Addofg == 0) opid = 0
            IF (opid <= 0) THEN

               !     put end table header
               WRITE(ucibf, 99003)(tnmbuf(i), i = 1, 12)
               99003 FORMAT("  END ", 12A1)
               CALL putuci(ucibf, i0, key)
               CALL getuci(i0, key, ucibf)
               Erec = key

               !     data structure needs to know that this table now exists
               IF (Tclu == 130 .AND. Tgrp == 112) THEN
                  CALL putkwd(i3, idno, tnmbuf, Srec, Erec, retcod)
               ELSE
                  CALL putkwd(i1, idno, tnmbuf, Srec, Erec, retcod)
               END IF
               EXIT Loop_1_2
            END IF
         END DO
      END IF
   END DO Loop_1_2

END SUBROUTINE estadd


SUBROUTINE putglo(Sdatim, Edatim, Outlev, Spout, Resmfg, Runfg, Unit, Rninfo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Spout
   INTEGER, INTENT(IN) :: Resmfg
   INTEGER, INTENT(IN) :: Runfg
   INTEGER, INTENT(IN) :: Unit
   CHARACTER(80) :: Rninfo
   !
   ! Local variable declarations
   !
   INTEGER :: i0, i1, ityp, key, keynd, keyst
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put global block back into memory uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     OUTLEV - run interpreter output level
   !     SPOUT  - special actions output level
   !     RESMFG - resume flag - 0:standard mode, 1:resume mode
   !     RUNFG  - run flag - 1:run with no errors
   !                         0:just interp
   !     UNIT   - english/metric units flag (english-1,metric-2)
   !     RNINFO - character string of run information

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     find table in uci (type 2 from hspf.seq, grp 22, col 3
   ityp = 2
   CALL getse(ityp, i1, keyst, keynd)
   IF (keyst/=0) THEN
      !       putting global block
      key = keyst
      CALL getuci(i0, key, ucibf)
      CALL repuci(key, Rninfo)
      !       put dates and times
      CALL getuci(i0, key, ucibf)
      WRITE(ucibf, 99001, ERR=50) Sdatim, Edatim

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2X, "START   ", i8, 4(1X, i2), "  END", i8, 4(1X, i2))
      CALL repuci(key, ucibf)
      !       put the "level" for quantity of run interpreter output
      50 CALL getuci(i0, key, ucibf)
      WRITE(ucibf, 99002, ERR=100) Outlev, Spout
      99002 FORMAT(2X, "RUN INTERP OUTPUT LEVEL", 2I5)
      CALL repuci(key, ucibf)
      !       ascertain functions to be performed in this run
      100 CALL getuci(i0, key, ucibf)
      WRITE(ucibf, 99003, ERR=150) Resmfg, Runfg, Unit
      99003 FORMAT(2X, "RESUME ", i5, " RUN ", i5, "            ", "       UNIT SYSTEM ", i5)
      150 CALL repuci(key, ucibf)
   END IF

END SUBROUTINE putglo


SUBROUTINE xblock(Blkno, Init, Retkey, Cbuff, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Blkno
   INTEGER :: Init
   INTEGER, INTENT(OUT) :: Retkey
   CHARACTER(80) :: Cbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: lrtkey, rectyp
   EXTERNAL xblockex
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return one line of selected block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BLKNO  - block id number
   !     CBUFF  - character string containing line of block
   !     INIT   - initialization flag (get first line of block)
   !     RETKEY - key of returned record
   !     RETCOD - return flag  -1 does not exist
   !                            1 returned header
   !                            2 returned normal record
   !                           10 no more to return

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   lrtkey = 0
   CALL xblockex(Blkno, Init, lrtkey, Cbuff, rectyp, Retcod)
   Retkey = lrtkey

END SUBROUTINE xblock


SUBROUTINE xblockex(Blkno, Init, Retkey, Cbuff, Rectyp, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Blkno
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(INOUT) :: Retkey
   CHARACTER(80), INTENT(OUT) :: Cbuff
   INTEGER :: Rectyp
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, SAVE :: erec, key
   INTEGER :: i0, i1, lev, srec
   CHARACTER(1), DIMENSION(80) :: obuf1
   CHARACTER(80) :: obuff, ucibf
   EXTERNAL getse, getuciex
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return one line of selected block, extended to include rec type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BLKNO  - block id number
   !     CBUFF  - character string containing line of block
   !     INIT   - initialization flag (get first line of block)
   !     RETKEY - input-types of record to read
   !              output - key of returned record
   !     RECTYP - type of record returned   0 - normal record
   !                                       -1 - comment
   !                                       -2 - blank
   !     RETCOD - return flag  -1 does not exist
   !                            2 returned normal record
   !                           10 no more to return

   !     + + + SAVE VARIABLES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   IF (Retkey < 0) THEN
      lev = Retkey
   ELSE
      !       user has not asked for comments/blanks thru RETKEY
      lev = 0
   END IF

   Retcod = 0
   Retkey = 0
   Rectyp = 0

   IF (Init/=0) THEN
      IF (Init == 1) THEN
         !         see if this table exists, start and end
         CALL getse(Blkno, i1, srec, erec)
         key = srec
      ELSE
         !         already know start and end of mass-link or ftable
         erec = mod(Init, 10000)
         srec = (Init - erec) / 10000
         !         skip first record
         key = srec
         CALL getuciex(i0, key, ucibf, Rectyp)
         !         WRITE(*,*) 'XBLOCK:',SREC,EREC,KEY,UCIBF
      END IF
      !         this table does not exist
      IF (srec == 0) Retcod = -1
   END IF

   IF (Retcod >= 0) THEN
      !       get record
      CALL getuciex(lev, key, ucibf, Rectyp)
      !       WRITE(*,*) 'XBLOCK:',SREC,EREC,KEY,UCIBF
      Cbuff = ucibf
      IF (key == erec) THEN
         !         done with table
         Retcod = 10
      ELSE
         !         normal record
         Retcod = 2
      END IF
      Retkey = key
   END IF

END SUBROUTINE xblockex


SUBROUTINE xtable(Msgfl, Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Msgfl
   INTEGER :: Omcode
   INTEGER :: Tabno
   INTEGER :: Uunits
   INTEGER :: Init
   INTEGER :: Addfg
   INTEGER :: Occur
   INTEGER, INTENT(OUT) :: Retkey
   CHARACTER(80) :: Cbuff
   INTEGER :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: lrtkey, rectyp
   EXTERNAL xtableex
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return one line of selected table

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - message file unit number
   !     OMCODE - operation code  121-perlnd,122-implnd
   !     TABNO  - table id number  1-activity
   !     UUNITS - system of units   1-english, 2-metric
   !     CBUFF  - character string containing line of table
   !     INIT   - initialization flag (get first line of table)
   !     ADDFG  - add table if missing
   !     OCCUR  - occurance of table
   !     RETKEY - key of record returned
   !     RETCOD - return flag  -1 does not exist
   !                            1 returned header
   !                            2 returned normal record
   !                           10 no more to return
   !                         -999 bad table number

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   lrtkey = 0
   CALL xtableex(Msgfl, Omcode, Tabno, Uunits, Init, Addfg, Occur, lrtkey, Cbuff, rectyp, Retcod)
   Retkey = lrtkey

END SUBROUTINE xtable


SUBROUTINE xtableex(Msgfl, Omcode, Tabno, Uunits, Init, Addfg, Occur, Retkey, Cbuff, Rectyp, &
      & Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXFLD = 30
   !
   ! Dummy argument declarations
   !
   INTEGER :: Msgfl
   INTEGER :: Omcode
   INTEGER :: Tabno
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Init
   INTEGER, INTENT(IN) :: Addfg
   INTEGER :: Occur
   INTEGER, INTENT(INOUT) :: Retkey
   CHARACTER(80) :: Cbuff
   INTEGER, INTENT(INOUT) :: Rectyp
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(MXFLD), SAVE :: apos, flen, idef, imax, imin, scol
   INTEGER :: cont, i, i0, i1, i78, initfg, itmp, lev, numrec, olen, operno, sgrp
   INTEGER, SAVE :: erec, hedcnt, key, nflds, nmhdrw, srec
   CHARACTER(1), DIMENSION(MXFLD), SAVE :: ftyp
   CHARACTER(1), DIMENSION(78, 5), SAVE :: hdrbuf
   CHARACTER(1), DIMENSION(80) :: obuf1
   CHARACTER(80) :: obuff, ucibf
   REAL, DIMENSION(MXFLD), SAVE :: rdef, rmax, rmin
   INTEGER, DIMENSION(4) :: tabgrp
   EXTERNAL carvar, estadd, getse, getuci, getuciex, rngchk, wmsgtt, wmsgtx
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return one line of selected table, extended to include rec type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - message file unit number
   !     OMCODE - operation code  121-perlnd,122-implnd
   !     TABNO  - table id number  1-activity
   !     UUNITS - system of units   1-english, 2-metric
   !     CBUFF  - character string containing line of table
   !     INIT   - initialization flag (get first line of table)
   !     ADDFG  - add table if missing
   !     OCCUR  - occurance of table
   !     RETKEY - input-types of record to read
   !              output - key of returned record
   !     RECTYP - type of record returned   0 - normal record
   !                                       -1 - comment
   !                                       -2 - blank
   !     RETCOD - return flag  -1 does not exist
   !                            1 returned header
   !                            2 returned normal record
   !                            3 returned comment
   !                           10 no more to return
   !                         -999 bad table number

   !     + + + PARAMETERS + + +

   !     + + + SAVE VARIABLES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i78 = 78

   Rectyp = 0
   Retcod = 0
   IF (Retkey < 0) THEN
      lev = Retkey
   ELSE
      !       user has not asked for comments/blanks thru RETKEY
      lev = 0
   END IF
   Retkey = 0

   operno = Omcode - 120

   !     write(*,*) 'XTABLEEX:',MSGFL,OMCODE,TABNO,UUNITS,INIT,ADDFG,OCCUR
   IF (Init == 1) THEN
      !       first read addresses for this table, english and metric
      sgrp = 1
      initfg = 1
      numrec = 0
      Loop_1_1: DO
         olen = 80
         CALL wmsgtt(Msgfl, Omcode, sgrp, initfg, olen, obuf1, cont)
         numrec = numrec + 1
         IF (numrec == Tabno) THEN
            READ(obuff, 99001)(tabgrp(i), i = 1, 4)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(22X, 4(4X, i3))
         END IF
         initfg = 0
         !         loop back if more
         IF (cont/=1 .OR. numrec == Tabno) THEN

            IF (numrec/=Tabno) THEN
               !         big problem here, requested table number invalid
               WRITE(*, *) "XTABLE problem, invalid table ", Omcode, Tabno
               Retcod = -999
            ELSE
               hedcnt = 0
               !         see if this table exists
               i = (operno * 1000) + Tabno
               CALL getse(i, Occur, srec, erec)
               sgrp = tabgrp(Uunits)
               !         WRITE(*,*) 'XTABLE:found:',SREC,EREC,SGRP,ADDFG
               IF (srec == 0) THEN
                  IF (Addfg == 1) THEN
                     !             this table does not exist, add it
                     CALL estadd(Msgfl, Omcode, sgrp, Tabno, operno, i1, srec, erec)
                     !             WRITE(*,*) 'XTABLE:added:',SREC,EREC
                  ELSE
                     Retcod = -1
                  END IF
               END IF
               IF (srec > 0) THEN
                  !           read info for this type of table from message file
                  key = srec
                  CALL wmsgtx(Msgfl, Omcode, sgrp, nflds, scol, flen, ftyp, apos, imin, imax, &
                        & idef, rmin, rmax, rdef, nmhdrw, hdrbuf, itmp)
                  !           WRITE(*,*) 'XTABLE:',KEY,SREC,EREC,NMHDRW,HEDCNT
               END IF
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   IF (Retcod == 0) THEN
      IF (nmhdrw > hedcnt) THEN
         !         return a header row here
         hedcnt = hedcnt + 1
         Cbuff = " "
         CALL carvar(i78, hdrbuf(1, hedcnt), i78, Cbuff)
         Retcod = 1
         Retkey = -1
      ELSE
         !         no more header rows to return, get regular record
         CALL getuciex(lev, key, ucibf, Rectyp)
         IF (key == erec) THEN
            !           done with table
            Retcod = 10
         ELSE IF (Rectyp == 0) THEN
            !           expand range of operations if needed
            CALL rngchk(operno, key, ucibf)
            Cbuff = ucibf
            Retcod = 2
            Retkey = key
         ELSE IF (Rectyp == -1) THEN
            !           comment
            Cbuff = ucibf
            Retcod = 3
            Retkey = key
         END IF
      END IF
   END IF

END SUBROUTINE xtableex


SUBROUTINE xclugp(Msgfl, Omcode, Tabno, Uunits, Chkest, Sclu, Sgrp, Isect, Irept, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Msgfl
   INTEGER :: Omcode
   INTEGER :: Tabno
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Chkest
   INTEGER, INTENT(OUT) :: Sclu
   INTEGER :: Sgrp
   INTEGER, INTENT(OUT) :: Isect
   INTEGER, INTENT(OUT) :: Irept
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   INTEGER :: cont, erec, i, i1, initfg, lgrp, numrec, olen, operno, srec
   CHARACTER(1), DIMENSION(80) :: obuf1
   CHARACTER(80) :: obuff
   INTEGER, DIMENSION(4) :: tabgrp
   EXTERNAL estadd, getse, wmsgtt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return group and cluster number of selected table

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MSGFL  - message file unit number
   !     OMCODE - operation code  121-perlnd,122-implnd,3-opseq,4-ftab
   !     TABNO  - table id number  1-activity
   !     UUNITS - system of units   1-english, 2-metric
   !     RETCOD - return flag  -1 block does not exist
   !     SGRP   - screen group
   !     SCLU   - screen cluster
   !     CHKEST - check existance of this table flag
   !     ISECT  - section number to which this table belongs
   !     IREPT  - number of times this table can occur

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuf1)

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   Retcod = 0
   Isect = 0

   IF (Omcode >= 100) THEN
      !       operation type table
      !       first read addresses for this table, english and metric
      lgrp = 1
      initfg = 1
      numrec = 0
      Loop_1_1: DO
         olen = 80
         CALL wmsgtt(Msgfl, Omcode, lgrp, initfg, olen, obuf1, cont)
         numrec = numrec + 1
         IF (numrec == Tabno) THEN
            READ(obuff, 99001)(tabgrp(i), i = 1, 4)

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(22X, 4(4X, i3))
            READ(obuff, 99002) Irept, Isect
            99002 FORMAT(3X, i3, 51X, i3)
         END IF
         initfg = 0
         !         loop back if more
         IF (cont/=1 .OR. numrec == Tabno) THEN
            Sgrp = tabgrp(Uunits)
            Sclu = Omcode

            IF (numrec/=Tabno) THEN
               !         big problem here, requested table number invalid
               WRITE(99, *) "XCLUGP problem, invalid table ", Omcode, Tabno
               Retcod = -999
            ELSE IF (Chkest > 0) THEN
               !         see if this table exists
               operno = Omcode - 120
               i = (operno * 1000) + Tabno
               CALL getse(i, i1, srec, erec)
               !           this table does not exist, add it
               IF (srec == 0) CALL estadd(Msgfl, Omcode, Sgrp, Tabno, operno, i1, srec, erec)
            END IF
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   ELSE
      !       block type table
      !       see if this table exists, start and end
      IF (Chkest > 0) THEN
         CALL getse(Omcode, i1, srec, erec)
         !           this table does not exist
         IF (srec == 0) Retcod = -1
      END IF
      Sclu = 53
      IF (Omcode == 3) THEN
         !         opn sequence
         Sgrp = 21
      ELSE IF (Omcode == 4) THEN
         !         ftables
         Sgrp = 36
      ELSE IF (Omcode == 5) THEN
         !         ext sources
         Sgrp = 150
      ELSE IF (Omcode == 6) THEN
         !         formats
         Sgrp = -99
         Retcod = -1
      ELSE IF (Omcode == 7) THEN
         !         network
         Sgrp = 170
      ELSE IF (Omcode == 8) THEN
         !         ext targets
         Sgrp = 180
      ELSE IF (Omcode == 9) THEN
         !         spec-actions
         Sgrp = 41
      ELSE IF (Omcode == 10) THEN
         !         schematic
         Sgrp = 190
      ELSE IF (Omcode == 11) THEN
         !         mass-link
         Sgrp = 200
      ELSE IF (Omcode == 12) THEN
         !         files
         Sgrp = 50
      ELSE IF (Omcode == 13) THEN
         !         category
         Sgrp = 55
      ELSE IF (Omcode == 14) THEN
         !         month-data
         Sgrp = 60
      ELSE IF (Omcode == 15) THEN
         !         pathnames
         Sgrp = 65
      END IF
   END IF

END SUBROUTINE xclugp


SUBROUTINE rngchk(Operno, Key, Ucibf)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Operno
   INTEGER, INTENT(IN) :: Key
   CHARACTER(80), INTENT(INOUT) :: Ucibf
   !
   ! Local variable declarations
   !
   CHARACTER(5) :: blnk5, ceno
   INTEGER :: count, eno, i0, opid, sno, tmpkey
   CHARACTER(80) :: tmpbf
   EXTERNAL getnxt, getuci, putuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     check to see if this record specifies a range of operations,
   !     if so send back one record for each operation

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     OPERNO - operation number
   !     UCIBF  - record read from in-memory uci
   !     KEY    - key corresponding to this record

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   blnk5 = "     "

   !     check to see if ending number has been entered in range
   READ(Ucibf, 99002) ceno
   99002 FORMAT(5X, a5, 70X)
   IF (ceno/=blnk5) THEN
      !       something in end of range field, check it
      READ(Ucibf, 99001) sno, eno

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(2I5, 70X)
      IF (eno/=sno) THEN
         !         need to expand out this range
         Ucibf(6:10) = blnk5
         !         look for operation of this type
         tmpbf = Ucibf
         tmpkey = Key
         opid = sno - 1
         count = 0
         Loop_1_1: DO
            CALL getnxt(Operno, opid)
            IF (opid > 0 .AND. opid <= eno) THEN
               !             found an operation in the range
               count = count + 1
               WRITE(ceno, 99003) opid

               !     + + + OUTPUT FORMATS + + +
               99003 FORMAT(i5)
               tmpbf(1:5) = ceno
               IF (count == 1) THEN
                  !               first occurance, replace record read
                  CALL repuci(tmpkey, tmpbf)
                  Ucibf = tmpbf
               ELSE
                  !               add this record to in-memory uci
                  CALL putuci(tmpbf, i0, tmpkey)
                  !               get next record number
                  CALL getuci(i0, tmpkey, tmpbf)
               END IF
            END IF
            IF (opid == 0 .OR. opid >= eno) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE rngchk


SUBROUTINE gmtbno(Bid, Init, Tbinfo)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Bid
   INTEGER :: Init
   INTEGER, INTENT(INOUT), DIMENSION(3) :: Tbinfo
   !
   ! Local variable declarations
   !
   INTEGER, EXTERNAL :: chrint, strfnd
   CHARACTER(6) :: cname
   INTEGER, SAVE :: erec, savrec, srec
   INTEGER :: i0, key, savkey
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get id numbers of multiple table blocks (ftables and mass-links)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     BID    - block id number 11-masslink 4-ftables
   !     INIT   - init flag, start from beginning of block
   !     TBINFO - array of info about each table (1)=table id
   !                                             (2)=starting key
   !                                             (3)=ending key

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + SAVE VARIABLES + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Tbinfo(1) = 0
   Tbinfo(2) = 0
   Tbinfo(3) = 0

   IF (Init == 1) THEN
      CALL getse(Bid, Init, srec, erec)
      !       WRITE(*,*) 'GMTBNO:srec:',SREC,EREC
      IF (srec > 0) THEN
         !         at least one exists
         savrec = srec
         IF (Bid == 4) THEN
            cname = "FTABLE"
         ELSE
            cname = "MASS-L"
         END IF
      ELSE
         savrec = 0
      END IF
   END IF

   IF (savrec > 0) THEN
      key = savrec
      Loop_1_1: DO
         !         look at records in in-memory uci for start and end of table
         savkey = key
         CALL getuci(i0, key, ucibf)
         !         WRITE(*,*) 'GMTBNO:',SAVKEY,KEY,UCIBF
         IF (ucibf(3:8) == cname) THEN
            !           found beginning of desired table
            Tbinfo(2) = savkey
            IF (Bid == 4) THEN
               READ(ucibf, 99001) Tbinfo(1)

               !     + + + INPUT FORMATS + + +
               99001 FORMAT(12X, i3)
            ELSE
               READ(ucibf, 99002) Tbinfo(1)
               99002 FORMAT(12X, i8)
            END IF
            !           WRITE(*,*) 'GMTBNO:fnd start',TBINFO(1)
         ELSE IF (ucibf(3:5) == "END") THEN
            !           found end of block, so done
            Tbinfo(3) = savkey
            !           WRITE(*,*) 'GMTBNO:fnd end  ',TBINFO(1)
         END IF
         IF (key == erec .OR. Tbinfo(3)/=0) THEN
            savrec = key
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE gmtbno


SUBROUTINE getocr(Id, Noccur)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Id
   INTEGER, INTENT(OUT) :: Noccur
   !
   ! Local variable declarations
   !
   INTEGER :: erec, i, srec
   EXTERNAL getse
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get number of occurrances of this table

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     ID     - table id number
   !     NOCCUR - number of occurrances of this table

   !     + + + EXTERNALS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   i = 0
   Loop_1_1: DO
      i = i + 1
      CALL getse(Id, i, srec, erec)
      IF (srec <= 0) THEN

         Noccur = i - 1
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE getocr
