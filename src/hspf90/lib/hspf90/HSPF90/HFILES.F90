SUBROUTINE filblk(Usrfl, Files, Retcod)
   USE hspf_file_block_state, ONLY: &
         numfil, &
         funit, &
         ftype, &
         fname
   USE hspf_dss_file_state, ONLY: &
         maxdss, &
         dssopn, &
         ifltab
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process HSPF Files Block.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Usrfl
   INTEGER, INTENT(INOUT), DIMENSION(15) :: Files
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     USRFL   - fortran unit number for user's input file
   !     FILES   - integer array of hspf file unit numbers
   !     RETCOD  - error return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: cmessu, cmlevl, cmunit, cnop, ctss, cunit, prgnam
   CHARACTER(12), SAVE :: cprog
   INTEGER, SAVE :: i0

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: acc, stat
   INTEGER :: base, filfnd, filx, i, id, istat, rcl, ret
   CHARACTER(30) :: binfrm, frm
   CHARACTER(6) :: cdss, ckey
   CHARACTER(64) :: defnam, filnam

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: chrdig

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA cnop/"NOP   "/, cmessu/"MESSU "/, ctss/"TSS   "/, cmlevl/"MLEVEL"/, cunit/"UNIT  "/, &
         & cmunit/"MUNIT "/, cprog/"PROGRAM     "/
   DATA prgnam/"HSPF12"/
   DATA i0/0/

   !  + + + EXTERNALS + + +
   EXTERNAL attach, attend, binit, filopn, omsini, rdflbk, wdbopn, xgtrcl, xplfrm, zipi, zopen, &
         & zset

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (abs(Usrfl) > 0) THEN
      !       read files block from users input file and store in arrays
      filfnd = 0
      CALL rdflbk(abs(Usrfl), Files(15), filfnd, NUmfil, FType, FName, FUnit, Retcod)
   END IF

   !     process non-scratch disk files
   IF (Files(1) == 0) THEN
      !       run interpreter output file (messu)
      filx = 0
      i = 0
      Loop_1_1: DO
         i = i + 1
         IF (FType(i) == "MESSU") filx = i
         IF (filx/=0 .OR. i >= NUmfil) THEN

            IF (filx > 0) THEN
               defnam = FName(filx)
               Files(1) = FUnit(filx)
            ELSE
               defnam = "hspfecho.out"
               Files(1) = 14
            END IF

            CALL attach(i0, cmessu, defnam, cnop, filnam, istat)
            !         default name didn't change - reset to avoid truncation at 30
            !         characters
            IF (istat/=-1) filnam = defnam

            IF (istat <= 0) THEN
               !         try to open file
               acc = "SEQUENTIAL"
               frm = "FORMATTED"
               rcl = 132
               stat = "UNKNOWN"
               CALL filopn(acc, frm, rcl, stat, Files(1), filnam, ret)
            END IF
            Retcod = Retcod + ret
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   !     wdm files
   DO filx = 1, NUmfil
      IF (FType(filx)(1:3) == "WDM") THEN
         !         process this entry
         i = chrdig(FType(filx)(4:4))
         !           blank or invalid
         IF (i < 1) i = 1

         IF (Files(10 + i) == 0) THEN
            !           try to open file

            !           see if user specified alternate name on command line
            CALL attach(i0, FType(filx), FName(filx), cnop, filnam, istat)
            !             default name didn't change - reset to avoid truncation at 30
            !             characters
            IF (istat/=-1) filnam = FName(filx)

            IF (istat <= 0) THEN
               !             try to open file
               Files(10 + i) = FUnit(filx)
               CALL wdbopn(Files(10 + i), filnam, i0, ret)
            END IF
         END IF
         Retcod = Retcod + abs(ret)
      END IF
   END DO

   !     dss files

   CALL zipi(MAXDSS, i0, DSsopn)

   DO id = 1, MAXDSS

      !       construct dss character key
      IF (id <= 9) THEN
         WRITE(cdss, 99001) id

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT("DSS", i1, "  ")
      ELSE IF (id <= 99) THEN
         WRITE(cdss, 99002) id
         99002 FORMAT("DSS", i2, " ")
      END IF

      filx = 0
      DO i = 1, NUmfil
         IF (FType(i) == cdss) filx = i
      END DO

      IF (filx > 0) THEN
         CALL attach(i0, cdss, FName(filx), cnop, filnam, istat)
         !           default name didn't change - reset to avoid truncation at 30
         !           characters
         IF (istat/=-1) filnam = FName(filx)
         IF (istat <= 0) THEN
            !           try to open file
            CALL zset(cprog, prgnam, i0)
            CALL zset(cmunit, cmunit, Files(1))
            CALL zset(cunit, cunit, FUnit(filx))
            CALL zset(cmlevl, cmlevl, i0)
            CALL zopen(IFltab(1, id), filnam, ret)
            IF (ret == 0) DSsopn(id) = 1
         END IF
         Retcod = Retcod + abs(ret)
      END IF
   END DO

   IF (Files(10) == 0) THEN
      !       tss file
      filx = 0
      DO i = 1, NUmfil
         IF (FType(i) == "TSS") filx = i
      END DO

      IF (filx > 0) THEN
         CALL attach(i0, ctss, FName(filx), cnop, filnam, istat)
         !           default name didn't change - reset to avoid truncation at 30
         !           characters
         IF (istat/=-1) filnam = FName(filx)

         IF (istat <= 0) THEN
            !           try to open file
            Files(10) = FUnit(filx)
            acc = "DIRECT"
            frm = "UNFORMATTED"
            stat = "OLD"
            base = 512
            CALL xgtrcl(base, rcl)
            CALL filopn(acc, frm, rcl, stat, Files(10), filnam, ret)
         END IF
         Retcod = Retcod + ret
      END IF
   END IF

   !     initialize message output storage
   CALL omsini

   !     set up binary file format
   CALL binit(binfrm)

   !     binary output files
   IF (Usrfl > 0) THEN
      !       neg unit number used to indicate dont want to open bin file
      DO i = 1, NUmfil
         IF (FType(i) == "BINO ") THEN
            !           construct file unit character key
            IF (FUnit(i) <= 9) THEN
               WRITE(ckey, 99003) FUnit(i)
            ELSE IF (FUnit(i) <= 99) THEN
               WRITE(ckey, 99004) FUnit(i)
            END IF

            CALL attach(i0, ckey, FName(i), cnop, filnam, istat)
            !             default name didn't change - reset to avoid truncation at 30
            !             characters
            IF (istat/=-1) filnam = FName(i)

            IF (istat <= 0) THEN
               !             try to open file
               acc = "SEQUENTIAL"
               frm = binfrm
               rcl = 0
               stat = "UNKNOWN"
               CALL filopn(acc, frm, rcl, stat, FUnit(i), filnam, ret)
               IF (ret == 0) THEN
                  !               write an endfile to clear out anything existing
                  ENDFILE(FUnit(i))
                  CLOSE(FUnit(i))
                  CALL filopn(acc, frm, rcl, stat, FUnit(i), filnam, ret)
               END IF
            END IF
            Retcod = Retcod + ret
         END IF
      END DO
   END IF

   !     other input/output files
   DO i = 1, NUmfil
      IF (FType(i) == "     ") THEN
         !         construct file unit character key
         IF (FUnit(i) <= 9) THEN
            WRITE(ckey, 99003) FUnit(i)
         ELSE IF (FUnit(i) <= 99) THEN
            WRITE(ckey, 99004) FUnit(i)
         END IF

         CALL attach(i0, ckey, FName(i), cnop, filnam, istat)
         !           default name didn't change - reset to avoid truncation at 30
         !           characters
         IF (istat/=-1) filnam = FName(i)
         IF (istat <= 0) THEN
            !           try to open file
            acc = "SEQUENTIAL"
            frm = "FORMATTED"
            rcl = 132
            stat = "UNKNOWN"
            CALL filopn(acc, frm, rcl, stat, FUnit(i), filnam, ret)
         END IF
         Retcod = Retcod + ret
      END IF
   END DO

   !     do pltgen files, if vax
   CALL xplfrm(frm)
   IF (frm == "FORMATTED,CARRIAGECONTROL=LIST") THEN
      !       yes, this is a vax, so process
      DO i = 1, NUmfil
         IF (FType(i) == "PLTGEN") THEN
            !           this is a pltgen file
            acc = "SEQUENTIAL"
            rcl = 132
            stat = "UNKNOWN"
            CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
            Retcod = Retcod + ret
         END IF
      END DO
   END IF

   !     do unformatted dtsf/ptsf files
   DO i = 1, NUmfil
      IF (FType(i) == "FEQTSF") THEN
         !         this is an unformatted file
         acc = "SEQUENTIAL"
         frm = "UNFORMATTED"
         rcl = 0
         stat = "REPLACE"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
         Retcod = Retcod + ret
      END IF
   END DO

   !     do state variable status file
   DO i = 1, NUmfil
      IF (FType(i) == "STASAV") THEN
         Files(9) = FUnit(i)
         acc = "SEQUENTIAL"
         frm = "FORMATTED"
         rcl = 0
         stat = "OLD"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
      END IF
   END DO

   !     do update file
   DO i = 1, NUmfil
      IF (FType(i) == "UPDATE") THEN
         Files(8) = FUnit(i)
         acc = "SEQUENTIAL"
         frm = "FORMATTED"
         rcl = 0
         stat = "OLD"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
      END IF
   END DO

   !     do PEST supplemental file
   DO i = 1, NUmfil
      IF (FType(i) == "PESTSU") THEN
         Files(7) = FUnit(i)
         acc = "SEQUENTIAL"
         frm = "FORMATTED"
         rcl = 0
         stat = "OLD"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
      END IF
   END DO

   CALL attend
   99003 FORMAT("UNIT0", i1)
   99004 FORMAT("UNIT", i2)

END SUBROUTINE filblk


SUBROUTINE filopn(Acc, Frm, Rcl, Stat, Unitno, Filnam, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Open a file for HSPF.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(12), INTENT(IN) :: Acc
   CHARACTER(30), INTENT(IN) :: Frm
   INTEGER, INTENT(IN) :: Rcl
   CHARACTER(12), INTENT(IN) :: Stat
   INTEGER, INTENT(IN) :: Unitno
   CHARACTER(64), INTENT(IN) :: Filnam
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     ACC    - access code: "sequential" or "direct"
   !     FRM    - format code: "formatted" or "unformatted"
   !     RCL    - record length
   !     STAT   - status code: "old", "new", "unknown", or "scratch"
   !     UNITNO - file unit number
   !     FILNAM - file name to be opened
   !     RETCOD - error return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ios

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   IF (trim(Acc) == "SEQUENTIAL") THEN
      !       sequential
      OPEN(UNIT = Unitno, FILE=trim(Filnam), STATUS=Stat, ACCESS=trim(Acc), FORM=Frm, &
            &ACTION="READWRITE", ERR=100, IOSTAT=ios)

      !       direct access
   ELSE IF (trim(Stat) == "SCRATCH") THEN
      !         scratch file
      OPEN(UNIT = Unitno, STATUS=trim(Stat), ACCESS=trim(Acc), FORM=Frm, RECL=Rcl, ERR=100, &
            & IOSTAT=ios)
   ELSE
      !         permanent file
      OPEN(UNIT = Unitno, FILE=trim(Filnam), STATUS=Stat, ACCESS=trim(Acc), FORM=Frm, RECL=Rcl, &
            & ERR=100, IOSTAT=ios)
   END IF

   RETURN

   !       write error message to terminal
   100 Retcod = ios
   WRITE(*, 99001) Unitno, Filnam, Stat, Acc, Frm, Rcl, ios

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT("**************************************", &
         "**************************************", &
         & /, "* ERROR OPENING FOLLOWING FILE:", 44X, "*", /, "*", 74X, "*", /, "* UNIT   = ", &
         & i10, 54X, "*", /, "* FILE   = ", a65, "*", /, "* STATUS = ", a12, 52X, "*", /, &
         &"* ACCESS = ", a12, 52X, "*", /, "* FORMAT = ", a12, 52X, "*", /, "* RECLEN = ", i5, &
         & 59X, "*", /, "* IOS    = ", i5, 59X, "*", /, &
         &"**************************************", "**************************************")

END SUBROUTINE filopn


SUBROUTINE hsckfl(Unitno)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check whether a file encountered in the run interpreter
   !     is open.  If not, then open the file with the name
   !     'hspfxx.dat', where xx is the file unit number.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(INOUT) :: Unitno

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITNO  - fortran unit number for file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: rcl

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hsckflx

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rcl = 132
   CALL hsckflx(rcl, Unitno)

END SUBROUTINE hsckfl


SUBROUTINE hsckflx(Rcl, Unitno)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check whether a file encountered in the run interpreter
   !     is open.  If not, then open the file with the name
   !     'hspfxx.dat', where xx is the file unit number.
   !     Extended to include RCL as input argument.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Rcl
   INTEGER, INTENT(INOUT) :: Unitno

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UNITNO  - fortran unit number for file
   !     RCL     - record length

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: acc, stat
   CHARACTER(256) :: filnam
   CHARACTER(30) :: frm
   LOGICAL :: opnd
   INTEGER :: ret

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL filopn, xplfrm

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     check for pltgen file
   IF (Unitno > 9999) THEN
      !       pltgen file
      Unitno = Unitno - 9999
      !       check how format should read
      CALL xplfrm(frm)
   ELSE IF (Unitno < 0) THEN
      !       dtsf or ptsf file
      Unitno = Unitno + 9999
      frm = "UNFORMATTED"
   ELSE IF (Rcl == 0) THEN
      !         binary output file
      frm = "UNFORMATTED"
   ELSE
      !         regular sequential formatted file
      frm = "FORMATTED"
   END IF

   INQUIRE(UNIT = Unitno, OPENED=opnd)

   IF (.NOT.(opnd)) THEN
      !       a file is open with this unit number - do nothing
      !       file not open - open a sequential file with name
      !       hspfxx.dat where xx = unit number
      IF (Rcl == 0) THEN
         IF (Unitno <= 9) THEN
            WRITE(filnam, 99003) Unitno
            99003 FORMAT("hspf0", i1, ".bin")
         ELSE IF (Unitno <= 99) THEN
            WRITE(filnam, 99004) Unitno
            99004 FORMAT("hspf", i2, ".bin")
         END IF
      ELSE IF (Unitno <= 9) THEN
         WRITE(filnam, 99001) Unitno

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT("hspf0", i1, ".dat")
      ELSE IF (Unitno <= 99) THEN
         WRITE(filnam, 99002) Unitno
         99002 FORMAT("hspf", i2, ".dat")
      END IF

      acc = "SEQUENTIAL"
      stat = "UNKNOWN"
      CALL filopn(acc, frm, Rcl, stat, Unitno, filnam, ret)
   END IF

END SUBROUTINE hsckflx


SUBROUTINE rdflbk(Usrfl, Messfl, Filfnd, Numfil, Ftype, Fname, Funit, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read HSPF Files Block and store entries in arrays.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Usrfl
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(INOUT) :: Filfnd
   INTEGER, INTENT(OUT) :: Numfil
   CHARACTER(6), INTENT(OUT), DIMENSION(100) :: Ftype
   CHARACTER(64), INTENT(OUT), DIMENSION(100) :: Fname
   INTEGER, INTENT(OUT), DIMENSION(100) :: Funit
   INTEGER, INTENT(OUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     USRFL   - Fortran unit number for user's input file
   !     FILFND  - flag indicating current position in file:
   !               0 : FILES keyword not yet read (used by HSPF)
   !               1 :               already read (used by HYDRO2)
   !     FILES   - integer array of HSPF file unit numbers
   !     RETCOD  - error return code
   !     MESSFL  - message file unit number

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1) :: blank
   CHARACTER(1), DIMENSION(80) :: blank1, recbf1
   CHARACTER(80) :: blankl, recbuf
   CHARACTER(1), DIMENSION(3) :: cmnt
   INTEGER :: fil, i, i3, i80, iopt, sclu, sgrp
   CHARACTER(12) :: filstr

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(blankl, blank1(1))
   EQUIVALENCE(recbuf, recbf1(1))

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: strfnd

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL hdmest

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Retcod = 0
   i3 = 3
   i80 = 80
   sclu = 201
   blank = " "
   DO i = 1, 80
      blank1(i) = blank
   END DO

   cmnt(1) = "*"
   cmnt(2) = "*"
   cmnt(3) = "*"
   Numfil = 0
   100 DO
      READ(Usrfl, 99001, END=200) recbuf

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(a80)
      !       check whether a comment line or blank
      IF ((strfnd(i80, recbf1, i3, cmnt) == 0) .AND. (recbuf/=blankl)) THEN
         !         noncomment line - process
         READ(recbuf, 99002) filstr
         99002 FORMAT(a10)
         IF (filstr == "FILES       ") THEN
            !           found FILES block
            Filfnd = 1
            CYCLE
         ELSE IF (filstr == "END FILES ") THEN
            !           found end of FILES block
            IF (Filfnd == 0) THEN
               !             never found start of files block, fatal error
               sgrp = 60
               iopt = 1
               CALL hdmest(iopt, Messfl, sclu, sgrp)
               Retcod = 1
            END IF
            Filfnd = 2
         END IF
         IF (Filfnd == 1) THEN
            !           currently in FILES block - process a line
            fil = Numfil + 1
            Numfil = fil
            READ(recbuf, 99003, ERR=110) Ftype(fil), Funit(fil), Fname(fil)
            99003 FORMAT(a6, 2X, i5, 3X, a64)

            GOTO 300
            110 WRITE(*, *) " ERROR READING ENTRY IN FILES BLOCK"
         END IF
      END IF
      GOTO 300
   END DO
   200 IF (Filfnd == 0) THEN
      iopt = 1
      sgrp = 61
      CALL hdmest(iopt, Messfl, sclu, sgrp)
      Retcod = 2
   ELSE IF (Filfnd == 1) THEN
      iopt = 1
      sgrp = 62
      CALL hdmest(iopt, Messfl, sclu, sgrp)
      Retcod = 3
   END IF
   300 IF (Filfnd <= 1 .AND. Numfil < 100 .AND. Retcod == 0) GOTO 100

END SUBROUTINE rdflbk


SUBROUTINE filclo
   USE hspf_file_block_state, ONLY: &
         numfil, &
         funit, &
         ftype
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Close files in HSPF Files Block (except wdm files)

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: fnum, i
   CHARACTER(3) :: ftyp
   LOGICAL :: opfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NUmfil
      fnum = FUnit(i)
      ftyp = FType(i)(1:3)
      IF (ftyp/="WDM") THEN
         INQUIRE(UNIT = fnum, OPENED=opfg)
         !           WRITE(99,*) 'HFILES:FILCLO:close unit:',FNUM
         !           WRITE(99,*) 'HFILES:FILCLO:not open  :',FNUM
         IF (opfg) CLOSE(UNIT = fnum)
         !         WRITE(99,*) 'HFILES:FILCLO:wdm not cl:',FNUM
      END IF
   END DO

END SUBROUTINE filclo


SUBROUTINE filtsf
   USE hspf_file_block_state, ONLY: &
         numfil, &
         funit, &
         ftype, &
         fname
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Close and reopen tsf files

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(12) :: acc, stat
   CHARACTER(30) :: frm
   INTEGER :: i, rcl, ret

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL filopn

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, NUmfil
      IF (FType(i) == "FEQTSF") THEN
         !         this is an feq tsf file
         CLOSE(UNIT = FUnit(i))
         acc = "SEQUENTIAL"
         frm = "UNFORMATTED"
         rcl = 0
         stat = "UNKNOWN"
         CALL filopn(acc, frm, rcl, stat, FUnit(i), FName(i), ret)
      END IF
   END DO

END SUBROUTINE filtsf


SUBROUTINE repfil(Oldfil, Newfil)
   USE hspf_file_block_state, ONLY: &
         fname
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Replace a file name in common block with a new name from a new
   !     scenario.  Called from NEWAQT in GenScn, resides here to use
   !     the files common block.

   !  + + + DUMMY ARGUMENTS + + +
   CHARACTER(64), INTENT(IN) :: Oldfil
   CHARACTER(64), INTENT(IN) :: Newfil

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OLDFIL  - name of file in old scenario
   !     NEWFIL  - name of file in new scenario

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i = 1
   Loop_1_1: DO
      IF (FName(i) == Oldfil) THEN
         !         this is the one to change
         FName(i) = Newfil
         i = 101
      ELSE
         i = i + 1
      END IF
      IF (i > 100) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE repfil


SUBROUTINE hsvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Dummy routine to include unix what version information for the
   !     hspf library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE hsvrsn
