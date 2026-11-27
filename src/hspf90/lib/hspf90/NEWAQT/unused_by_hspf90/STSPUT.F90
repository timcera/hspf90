!

SUBROUTINE stspfa(Srec, Erec, Intfg, Uvquan, Uvname, Desc1, Tmin, Tmax, Tdef, Mxuvq, Nrow, Datflg, &
      & Conflg, Akey, Aval, Amin, Amax, Adef, Aint, Cac, Auvq, Cdesc, Acond)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxuvq
   INTEGER, INTENT(IN) :: Srec
   INTEGER, INTENT(IN) :: Erec
   INTEGER, INTENT(IN) :: Intfg
   CHARACTER(6), INTENT(IN) :: Uvquan
   CHARACTER(6), INTENT(IN) :: Uvname
   CHARACTER(64), INTENT(IN) :: Desc1
   REAL, INTENT(IN) :: Tmin
   REAL, INTENT(IN) :: Tmax
   REAL, INTENT(IN) :: Tdef
   INTEGER, INTENT(INOUT) :: Nrow
   INTEGER, INTENT(INOUT), DIMENSION(Mxuvq) :: Datflg
   INTEGER, INTENT(INOUT), DIMENSION(Mxuvq) :: Conflg
   INTEGER, INTENT(INOUT), DIMENSION(Mxuvq) :: Akey
   REAL, INTENT(INOUT), DIMENSION(Mxuvq) :: Aval
   REAL, INTENT(INOUT), DIMENSION(Mxuvq) :: Amin
   REAL, INTENT(INOUT), DIMENSION(Mxuvq) :: Amax
   REAL, INTENT(INOUT), DIMENSION(Mxuvq) :: Adef
   INTEGER, INTENT(INOUT), DIMENSION(Mxuvq) :: Aint
   CHARACTER(1), INTENT(INOUT), DIMENSION(3, Mxuvq) :: Cac
   CHARACTER(6), INTENT(INOUT), DIMENSION(Mxuvq) :: Auvq
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxuvq) :: Cdesc
   CHARACTER(64), INTENT(INOUT), DIMENSION(Mxuvq) :: Acond
   !
   ! Local variable declarations
   !
   CHARACTER(64), DIMENSION(20) :: ccond
   INTEGER, EXTERNAL :: cknblv
   INTEGER :: concnt, eline, i, i0, itemp, key, stword
   CHARACTER(64) :: ctemp
   REAL :: rtemp
   CHARACTER(80) :: ucibf
   EXTERNAL getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find use of this uvquan within the special actions block

   !     + + + DUMMY ARGUMENTS + + +
   !     SREC   - starting record of special actions block
   !     EREC   - ending record of special actions block
   !     INTFG  - integer value flag
   !     UVQUAN - uvquan being searched for
   !     UVNAME - uvname being searched for
   !     NROW   - number of rows of uvquan records
   !     DESC1  - description of uvquan
   !     TMIN   - min value of this uvquan
   !     TMAX   - max value of this uvquan
   !     TDEF   - default value of this uvquan
   !     MXUVQ  - max number of uvquan records to store
   !     DATFLG - dated or undated special action flag
   !     CONFLG - conditional special action flag
   !     AKEY   - uci buffer keys for this record
   !     AVAL   - value for this special action
   !     AMIN   - min value for this special action
   !     AMAX   - max value for this special action
   !     ADEF   - default value for this special action
   !     AINT   - integer value flag
   !     CAC    - action code for this special action
   !     AUVQ   - uvquan name
   !     CDESC  - uvquan description
   !     ACOND  - conditional string if applicable

   !     + + + ARGUMENT DEFINITIONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   key = Srec
   CALL getuci(i0, key, ucibf)
   !     find first word in case line is a free-form conditional line
   i = 80
   stword = cknblv(i, ucibf)
   !       set dummy stword on blank line
   IF (stword < 1) stword = 1
   !     keep track of how many nested conditionals we're in
   concnt = 0
   100 IF (ucibf(stword:stword + 2) == "IF ") THEN
      !         opening of conditional
      concnt = concnt + 1
      eline = stword + 63
      !           cant run past 80 characters
      IF (eline > 80) eline = 80
      !         save text of conditional
      ccond(concnt) = ucibf(stword:eline)
   ELSE IF (ucibf(stword:stword + 5) == "END IF") THEN
      !         closing of conditional
      concnt = concnt - 1
   ELSE IF (ucibf(stword:stword + 6) == "ELSE IF") THEN
      !         else if term in conditional, save text
      eline = stword + 63
      !           cant run past 80 characters
      IF (eline > 80) eline = 80
      ccond(concnt) = ucibf(stword:eline)
   ELSE IF (ucibf(stword:stword + 3) == "ELSE") THEN
      !         else term in conditional, save text of previous
      ctemp = ccond(concnt)
      ccond(concnt) = ".NOT. " // ctemp
   ELSE IF ((ucibf(3:8) == "UVQUAN") .OR. (ucibf(3:8) == "DISTRB") .OR. (ucibf(3:8) == "UVNAME")) &
            THEN
      !         ignore this line
   ELSE IF (Uvname == ucibf(43:48)) THEN
      !         action line, see if record contains a real value
      IF (Intfg == 0) THEN
         !           read real number
         READ(ucibf, 99001, ERR=200) rtemp

         !     + + + INPUT FORMATS + + +
         99001 FORMAT(60X, g10.5)
      ELSE
         !           read integer
         READ(ucibf, 99002, ERR=200) itemp
         99002 FORMAT(60X, i10)
         rtemp = float(itemp)
      END IF
      IF (Nrow < Mxuvq) THEN
         !           save info in buffer
         Nrow = Nrow + 1
         Auvq(Nrow) = Uvquan
         Akey(Nrow) = key
         Aval(Nrow) = rtemp
         Cdesc(Nrow) = Desc1
         Amin(Nrow) = Tmin
         Amax(Nrow) = Tmax
         Adef(Nrow) = Tdef
         Aint(Nrow) = Intfg
         IF (ucibf(58:58) == " " .AND. ucibf(59:59) == " ") THEN
            !             need to move up action code two places
            Cac(1, Nrow) = ucibf(60:60)
            Cac(2, Nrow) = " "
            Cac(3, Nrow) = " "
         ELSE IF (ucibf(58:58) == " ") THEN
            !             need to move up action code one place
            Cac(1, Nrow) = ucibf(59:59)
            Cac(2, Nrow) = ucibf(60:60)
            Cac(3, Nrow) = " "
         ELSE
            !             just store action codes
            Cac(1, Nrow) = ucibf(58:58)
            Cac(2, Nrow) = ucibf(59:59)
            Cac(3, Nrow) = ucibf(60:60)
         END IF
         !           see if this special action is dated
         Datflg(Nrow) = 1
         READ(ucibf, 99003, ERR=120) itemp
         99003 FORMAT(20X, i4)
         IF (itemp > 0) Datflg(Nrow) = 2
         120 IF (concnt == 0) THEN
            !             not in a conditional
            Conflg(Nrow) = 1
         ELSE
            !             in a conditional
            Conflg(Nrow) = 2
            Acond(Nrow) = ccond(concnt)
         END IF
      END IF
   END IF
   200 CALL getuci(i0, key, ucibf)
   !       find first word in case line is a free-form conditional line
   i = 80
   stword = cknblv(i, ucibf)
   !         set dummy stword on blank line
   IF (stword < 1) stword = 1
   IF (key/=Erec) GOTO 100

END SUBROUTINE stspfa


SUBROUTINE stspgr(Uvqfil, Mxgrp, Mxrow, Igroup, Gnum, Gname, Gcont, Gdesc, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxgrp
   INTEGER, INTENT(IN) :: Mxrow
   INTEGER, INTENT(IN) :: Uvqfil
   INTEGER, INTENT(INOUT) :: Igroup
   INTEGER, INTENT(INOUT), DIMENSION(Mxgrp) :: Gnum
   CHARACTER(6), INTENT(OUT), DIMENSION(Mxgrp) :: Gname
   CHARACTER(6), INTENT(OUT), DIMENSION(Mxrow, Mxgrp) :: Gcont
   CHARACTER(64), INTENT(OUT), DIMENSION(Mxgrp) :: Gdesc
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(120) :: cstr1
   CHARACTER(120) :: cstrin
   INTEGER :: i120, ilen
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL cvarar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     read group information for special actions translator

   !     + + + DUMMY ARGUMENTS + + +
   !     UVQFIL - file containing uvquan information
   !     MXGRP  - max number of uvquan groups
   !     MXROW  - max number of elements in a uvquan group
   !     IGROUP - number of uvquan groups found
   !     GNAME  - name of each group
   !     GDESC  - description of each group
   !     GNUM   - number of uvquans in each group
   !     GCONT  - array of uvquans in each group
   !     RETCOD - return code, 1 if error reading file

   !     + + + ARGUMENT DEFINITIONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i120 = 120
   Retcod = 0
   DO

      READ(Uvqfil, 99001, ERR=100, END=99999) cstrin
      CALL cvarar(i120, cstrin, i120, cstr1)
      ilen = lenstr(i120, cstr1)
      IF (ilen > 0) THEN
         !         something on this line
         IF (Igroup < Mxgrp) THEN
            !           okay to add another group
            Igroup = Igroup + 1
            READ(cstrin, 99002, ERR=100, END=99999) Gname(Igroup), Gdesc(Igroup)
            99002 FORMAT(a6, 4X, a64)
            Gnum(Igroup) = 0
            Loop_2_1: DO

               READ(Uvqfil, 99001, ERR=100, END=99999) cstrin
               CALL cvarar(i120, cstrin, i120, cstr1)
               ilen = lenstr(i120, cstr1)
               IF (ilen > 0 .AND. Gnum(Igroup) < Mxrow) THEN
                  !               something on this line, read contents of this group
                  Gnum(Igroup) = Gnum(Igroup) + 1
                  READ(cstrin, 99003, ERR=100, END=99999) Gcont(Gnum(Igroup), Igroup)
                  99003 FORMAT(a6)
               END IF
               IF (ilen <= 0) EXIT Loop_2_1
            END DO Loop_2_1
         END IF
      END IF
   END DO

   !       error in reading uvquan file
   100 Retcod = 1

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a120)

   99999 END SUBROUTINE stspgr


SUBROUTINE uvq2ws(Uvquan, Srec, Erec, Intfg, Cwsloc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(6), INTENT(IN) :: Uvquan
   INTEGER, INTENT(IN) :: Srec
   INTEGER, INTENT(IN) :: Erec
   INTEGER, INTENT(OUT) :: Intfg
   CHARACTER(15), INTENT(OUT) :: Cwsloc
   !
   ! Local variable declarations
   !
   INTEGER :: i0, ifound, key
   CHARACTER(80) :: ucibf
   EXTERNAL getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     given a uvquan name, find the corresponding global workspace variable

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     UVQUAN - character string uvquan name
   !     SREC   - starting record of spec act block
   !     EREC   - ending record of spec act block
   !     CWSLOC - character string global workspace location
   !     INTFG  - integer value flag

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   ifound = 0

   !     look for this name in uvquan records
   key = Srec
   CALL getuci(i0, key, ucibf)
   Intfg = 0
   Loop_1_1: DO
      IF (ucibf(3:8) == "UVQUAN") THEN
         !         found a uvquan record
         IF (ucibf(10:15) == Uvquan) THEN
            !           save workspace location
            Cwsloc = ucibf(28:42)
            ifound = 1
            !             read as integer value
            IF (ucibf(43:43) == "2" .OR. ucibf(44:44) == "2" .OR. ucibf(45:45) == "2") Intfg = 1
         END IF
      END IF
      CALL getuci(i0, key, ucibf)
      IF (key == Erec .OR. ifound/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE uvq2ws


SUBROUTINE ws2uvn(Cwsloc, Srec, Erec, Uvname)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(15), INTENT(IN) :: Cwsloc
   INTEGER, INTENT(IN) :: Srec
   INTEGER, INTENT(IN) :: Erec
   CHARACTER(6), INTENT(OUT) :: Uvname
   !
   ! Local variable declarations
   !
   INTEGER :: i0, ifound, key
   CHARACTER(80) :: ucibf
   EXTERNAL getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     given a global workspace variable, find the corresponding uvname

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     UVNAME - character string uvname
   !     SREC   - starting record of spec act block
   !     EREC   - ending record of spec act block
   !     CWSLOC - character string global workspace location

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   ifound = 0

   !     look for this location in uvname records
   key = Srec
   CALL getuci(i0, key, ucibf)
   Loop_1_1: DO
      IF (ucibf(3:8) == "UVNAME") THEN
         !         found a uvname record
         IF (Cwsloc == ucibf(21:35)) THEN
            !           save uvname
            Uvname = ucibf(11:16)
            ifound = 1
         END IF
      END IF
      CALL getuci(i0, key, ucibf)
      IF (key == Erec .OR. ifound/=0) EXIT Loop_1_1
   END DO Loop_1_1

END SUBROUTINE ws2uvn


SUBROUTINE hdatgt(Sdate, Edate)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(5) :: Sdate
   INTEGER, INTENT(OUT), DIMENSION(5) :: Edate
   !
   ! Local variable declarations
   !
   INTEGER :: i0, i1, ityp, key, keynd, keyst
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get dates from uci file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     SDATE  - starting date of simulation
   !     EDATE  - ending date of simulation

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   !     find table in uci (type 2 from hspf.seq, grp 22, col 3
   ityp = 2
   CALL getse(ityp, i1, keyst, keynd)
   IF (keyst/=0) THEN
      !       found global block
      key = keyst
      CALL getuci(i0, key, ucibf)
      !       get dates and times
      CALL getuci(i0, key, ucibf)
      READ(ucibf, 99001) Sdate, Edate

      !     + + + INPUT FORMATS + + +
      99001 FORMAT(10X, i8, 4(1X, i2), 5X, i8, 4(1X, i2))
   END IF

END SUBROUTINE hdatgt


SUBROUTINE stspgg(Uvqfil, Initfg, Gname, Gdesc, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Uvqfil
   INTEGER, INTENT(IN) :: Initfg
   CHARACTER(6), INTENT(OUT) :: Gname
   CHARACTER(64), INTENT(OUT) :: Gdesc
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(120) :: cstr1
   CHARACTER(120) :: cstrin
   INTEGER :: erec, i1, i120, id, ilen, srec
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL cvarar, getse
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get group name and description for special actions translator

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     UVQFIL - file unit number for opened input uvquan file
   !     RETCOD - return code  1-no spec acts, 2-end of file, 3-err reading file
   !     INITFG - init flag 1-first time in
   !     GNAME  - group name
   !     GDESC  - group description

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i120 = 120

   Retcod = 0
   Gname = " "
   Gdesc = " "
   IF (Initfg == 1) THEN
      !       check to see if any special actions records exist
      id = 9
      CALL getse(id, i1, srec, erec)
   ELSE
      srec = 1
   END IF
   IF (srec == 0) THEN
      !       no special actions records exist in this uci file
      Retcod = 1
   ELSE
      Loop_1_1: DO
         !       have some special actions records
         !         read next line of uvquan file
         READ(Uvqfil, 99001, ERR=100, END=200) cstrin
         CALL cvarar(i120, cstrin, i120, cstr1)
         ilen = lenstr(i120, cstr1)
         IF (ilen <= 0) THEN
            DO
               !       get here on a blank line
               !         read next line of uvquan file
               READ(Uvqfil, 99001, ERR=100, END=200) cstrin
               CALL cvarar(i120, cstrin, i120, cstr1)
               ilen = lenstr(i120, cstr1)
               IF (ilen/=0) THEN
                  !       get here on next non-blank line
                  READ(cstrin, 99002, ERR=100, END=200) Gname, Gdesc
                  99002 FORMAT(a6, 4X, a64)
                  EXIT Loop_1_1
               END IF
            END DO
         END IF
      END DO Loop_1_1
   END IF

   RETURN
   !       error reading file
   100 Retcod = 3
   RETURN
   !       end of file
   200 Retcod = 2

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a120)

END SUBROUTINE stspgg


SUBROUTINE stspgu(Uvqfil, Uvquan, Cgroup, Uvdesc, Uvname, Umin, Umax, Udef, Intfg, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Uvqfil
   CHARACTER(6) :: Uvquan
   CHARACTER(6), INTENT(OUT) :: Cgroup
   CHARACTER(64), INTENT(OUT) :: Uvdesc
   CHARACTER(6), INTENT(INOUT) :: Uvname
   REAL, INTENT(OUT) :: Umin
   REAL, INTENT(OUT) :: Umax
   REAL, INTENT(OUT) :: Udef
   INTEGER :: Intfg
   INTEGER, INTENT(INOUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(120) :: cstr1
   CHARACTER(120) :: cstrin
   CHARACTER(15) :: cwloc
   INTEGER :: erec, i1, i120, id, ilen, srec
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL cvarar, getse, uvq2ws, ws2uvn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get uvquan name and description for special actions translator

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     UVQFIL - file unit number for opened input uvquan file
   !     INTFG  - integer value flag 1-integer 0-real
   !     RETCOD - return code  1-no spec acts, 2-end of file or blank,
   !                           3-err reading file
   !     UMIN   - min value for this uvquan
   !     UMAX   - max value for this uvquan
   !     UDEF   - default value for this uvquan
   !     UVQUAN - uvquan name
   !     CGROUP - group name
   !     UVNAME - uvquan workspace variable name
   !     UVDESC - description of uvquan

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   i120 = 120

   Retcod = 0
   Uvquan = " "
   Uvdesc = " "
   Intfg = 0
   !     check to see if any special actions records exist
   id = 9
   CALL getse(id, i1, srec, erec)
   IF (srec == 0) THEN
      !       no special actions records exist in this uci file
      Retcod = 1
   ELSE
      Loop_1_1: DO
         !       have some special actions records
         Uvname = " "
         !         read next line of uvquan file
         READ(Uvqfil, 99002, ERR=100, END=200) cstrin
         99002 FORMAT(a120)
         CALL cvarar(i120, cstrin, i120, cstr1)
         ilen = lenstr(i120, cstr1)
         IF (ilen > 0) THEN
            !           something on this line
            READ(cstrin, 99001, ERR=100, END=200) Uvquan, Uvdesc, Umin, Umax, Udef, Cgroup

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(a6, 4X, a64, 6X, 3G10.5, a6)
            cwloc = " "
            !           find global workspace location which corresponds to this uvquan
            CALL uvq2ws(Uvquan, srec, erec, Intfg, cwloc)
            !             found global workspace location, find corresponding uvname
            IF (cwloc/="               ") CALL ws2uvn(cwloc, srec, erec, Uvname)
         ELSE
            !           blank line
            Retcod = 2
         END IF
         IF (Retcod/=0 .OR. Uvname/="      ") EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   RETURN
   !       error reading file
   100 Retcod = 3
   RETURN
   !       end of file
   200 Retcod = 2

END SUBROUTINE stspgu


SUBROUTINE stspfn(Uvname, Intfg, Akey, Idat, Aval, Cac, Acond)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   CHARACTER(6), INTENT(IN) :: Uvname
   INTEGER, INTENT(IN) :: Intfg
   INTEGER, INTENT(INOUT) :: Akey
   INTEGER, INTENT(OUT), DIMENSION(5) :: Idat
   REAL, INTENT(OUT) :: Aval
   CHARACTER(1), INTENT(OUT), DIMENSION(3) :: Cac
   CHARACTER(64), INTENT(OUT) :: Acond
   !
   ! Local variable declarations
   !
   CHARACTER(64), DIMENSION(20), SAVE :: ccond
   INTEGER, EXTERNAL :: cknblv
   INTEGER, SAVE :: concnt
   CHARACTER(64) :: ctemp
   INTEGER :: eline, erec, i, i0, i1, id, itemp, key, srec, stword
   REAL :: rtemp
   CHARACTER(80) :: ucibf
   EXTERNAL getse, getuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     find next use of this uvquan within the special actions block

   !     + + + DUMMY ARGUMENTS + + +
   !     UVNAME - uvname being searched for
   !     INTFG  - integer value flag
   !     AKEY   - current uci key, -1 if at beginning of spec acts,
   !              0 if not found
   !     IDAT   - dates for this action, 0 if undated
   !     AVAL   - value for this special action
   !     CAC    - action code for this special action
   !     ACOND  - conditional string if applicable

   !     + + + ARGUMENT DEFINITIONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + SAVES + + +

   !     + + + INTRINSICS + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1

   id = 9
   CALL getse(id, i1, srec, erec)
   IF (Akey == -1) THEN
      !       initializing
      key = srec
      concnt = 0
   ELSE
      key = Akey
   END IF
   Akey = 0
   IF (srec > 0 .AND. key/=erec) THEN
      CALL getuci(i0, key, ucibf)
      !       find first word in case line is a free-form conditional line
      i = 80
      stword = cknblv(i, ucibf)
      !         set dummy stword on blank line
      IF (stword < 1) stword = 1
      50 IF (ucibf(stword:stword + 2) == "IF ") THEN
         !           opening of conditional
         concnt = concnt + 1
         eline = stword + 63
         !             cant run past 80 characters
         IF (eline > 80) eline = 80
         !           save text of conditional
         ccond(concnt) = ucibf(stword:eline)
      ELSE IF (ucibf(stword:stword + 5) == "END IF") THEN
         !           closing of conditional
         concnt = concnt - 1
      ELSE IF (ucibf(stword:stword + 6) == "ELSE IF") THEN
         !           else if term in conditional, save text
         eline = stword + 63
         !             cant run past 80 characters
         IF (eline > 80) eline = 80
         ccond(concnt) = ucibf(stword:eline)
      ELSE IF (ucibf(stword:stword + 3) == "ELSE") THEN
         !           else term in conditional, save text of previous
         ctemp = ccond(concnt)
         ccond(concnt) = ".NOT. " // ctemp
      ELSE IF ((ucibf(3:8) == "UVQUAN") .OR. (ucibf(3:8) == "DISTRB") .OR. (ucibf(3:8) == &
               "UVNAME")) &
               & THEN
         !           ignore this line
      ELSE IF (Uvname == ucibf(43:48)) THEN
         !           action line, see if record contains a real value
         IF (Intfg == 0) THEN
            !             read real number
            READ(ucibf, 99001, ERR=100) rtemp

            !     + + + INPUT FORMATS + + +
            99001 FORMAT(60X, g10.5)
         ELSE
            !             read integer
            READ(ucibf, 99002, ERR=100) itemp
            99002 FORMAT(60X, i10)
            rtemp = float(itemp)
         END IF
         !           return info
         Akey = key
         Aval = rtemp
         IF (ucibf(58:58) == " " .AND. ucibf(59:59) == " ") THEN
            !             need to move up action code two places
            Cac(1) = ucibf(60:60)
            Cac(2) = " "
            Cac(3) = " "
         ELSE IF (ucibf(58:58) == " ") THEN
            !             need to move up action code one place
            Cac(1) = ucibf(59:59)
            Cac(2) = ucibf(60:60)
            Cac(3) = " "
         ELSE
            !             just store action codes
            Cac(1) = ucibf(58:58)
            Cac(2) = ucibf(59:59)
            Cac(3) = ucibf(60:60)
         END IF
         !           see if this special action is dated
         READ(ucibf, 99003, ERR=60) Idat(1), Idat(2), Idat(3), Idat(4), Idat(5)
         99003 FORMAT(20X, i4, 4(1X, i2))
         GOTO 80
         60 Idat(1) = 0
         Idat(2) = 0
         Idat(3) = 0
         Idat(4) = 0
         Idat(5) = 0
         80 IF (concnt == 0) THEN
            !             not in a conditional
            Acond = " "
         ELSE
            !             in a conditional
            Acond = ccond(concnt)
         END IF
      END IF
      100 IF (Akey == 0) THEN
         CALL getuci(i0, key, ucibf)
         !           find first word in case line is a free-form conditional line
         i = 80
         stword = cknblv(i, ucibf)
         !             set dummy stword on blank line
         IF (stword < 1) stword = 1
      END IF
      IF (key/=erec .AND. Akey == 0) GOTO 50
   END IF

END SUBROUTINE stspfn


SUBROUTINE stsppn(Akey, Aval, Intfg, Idates, Ac)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Akey
   REAL, INTENT(IN) :: Aval
   INTEGER, INTENT(IN) :: Intfg
   INTEGER, INTENT(IN), DIMENSION(5) :: Idates
   CHARACTER(3) :: Ac
   !
   ! Local variable declarations
   !
   CHARACTER(1), DIMENSION(3) :: cac
   INTEGER :: i0, i3
   CHARACTER(80) :: ucibf
   EXTERNAL cvarar, getuci, preuci, repuci
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put uvquan name line to special actions block

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     AKEY   - uci buffer key for this record
   !     AVAL   - value for this special action
   !     INTFG  - integer value flag
   !     AC     - action code for this special action
   !     IDATES - dates for this special action

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i3 = 3

   CALL cvarar(i3, Ac, i3, cac)

   CALL preuci(Akey)
   CALL getuci(i0, Akey, ucibf)
   IF (cac(2) == " " .AND. cac(3) == " ") THEN
      !       need to move up action code two places
      ucibf(58:58) = " "
      ucibf(59:59) = " "
      ucibf(60:60) = cac(1)
   ELSE IF (cac(3) == " ") THEN
      !       need to move up action code one place
      ucibf(58:58) = " "
      ucibf(59:59) = cac(1)
      ucibf(60:60) = cac(2)
   ELSE
      !       just store action codes
      ucibf(58:58) = cac(1)
      ucibf(59:59) = cac(2)
      ucibf(60:60) = cac(3)
   END IF
   IF (Intfg == 0) THEN
      !       real number
      WRITE(ucibf(61:70), 99001) Aval

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(g10.5)
   ELSE
      !       integer
      WRITE(ucibf(61:70), 99002) int(Aval)
      99002 FORMAT(i10)
   END IF
   IF (Idates(1) == 0) THEN
      !       no, undated special action
      WRITE(ucibf(21:36), 99004)
      99004 FORMAT("                ")
   ELSE
      !       dated special action
      WRITE(ucibf(21:36), 99003) Idates(1), Idates(2), Idates(3), Idates(4), Idates(5)
      99003 FORMAT(i4, 4(1X, i2))
   END IF
   CALL repuci(Akey, ucibf)

END SUBROUTINE stsppn
