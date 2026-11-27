!

SUBROUTINE watini
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Local variable declarations
   !
   INTEGER :: i0, vers
   REAL :: misval
   INTEGER, DIMENSION(5) :: space
   INTEGER, DIMENSION(7) :: time
   EXTERNAL initat, initms, inwiox
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     initialize watstore parameters

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0

   space(1) = 35
   space(2) = 70
   space(3) = 150
   space(4) = 1
   space(5) = 1
   time(1) = 4
   time(2) = 6
   time(3) = 1
   time(4) = 1
   time(5) = 1
   time(6) = 1900
   time(7) = 1
   vers = 1
   !     initialize attribute arrays
   CALL initat(vers, space, time)
   !     initialize missing value
   misval = 0.0
   CALL initms(misval)
   !     set aide interaction to 'off'
   CALL inwiox(i0)

END SUBROUTINE watini


SUBROUTINE watinp(Messfl, Wdmsfl, Fe, Inwat, Ival, Rval, Csen, Cloc, Ccon, Id, Name, Csit, Ctype, &
      & Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Fe
   INTEGER, INTENT(IN) :: Inwat
   INTEGER, INTENT(IN), DIMENSION(6) :: Ival
   REAL, INTENT(IN), DIMENSION(7) :: Rval
   CHARACTER(8), INTENT(IN) :: Csen
   CHARACTER(8), INTENT(IN) :: Cloc
   CHARACTER(8), INTENT(IN) :: Ccon
   CHARACTER(8), INTENT(IN) :: Id
   CHARACTER(48), INTENT(IN) :: Name
   CHARACTER(2), INTENT(IN) :: Csit
   CHARACTER(4), INTENT(IN) :: Ctype
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   CHARACTER(1) :: blnk
   INTEGER :: dsn, i1, initfg, saind, salen, tmpdsn
   CHARACTER(1), DIMENSION(48) :: ostr1
   EXTERNAL cvarar, inwdvb, tsdsgn, tsdsm, tsespc, wdbsac, wdbsai, wdbsar, zipc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     input watstore files as wdm data sets

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - wdm file unit number
   !     MESSFL - message file unit number
   !     FE     - error file unit number
   !     INWAT  - watstore input file unit number
   !     IVAL   - array of integer attribute values
   !     RVAL   - array of real attribute values
   !     CSIT   - site id attribute
   !     CTYPE  - tstype attribute
   !     CSEN   - scenario name
   !     CLOC   - location name
   !     CCON   - contituent name
   !     ID     - station id
   !     NAME   - station name
   !     RETCOD - return code 1-already exists, 0-okay

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1
   dsn = 1
   initfg = 1
   blnk = " "

   !     see if we have one of these in wdm file
   CALL tsespc(Csen, Cloc, Ccon)
   tmpdsn = 0
   CALL tsdsm(tmpdsn)
   IF (tmpdsn > 0) THEN
      !       yes, found this data set, dont add another
      !       need to advance in watstore file
      !        CALL INWDVA (FE,INWAT,INITFG)
      Retcod = 1
   ELSE
      !       no, need to add it
      !        write(*,*) 'calling inwdvb'
      BACKSPACE(Inwat)
      BACKSPACE(Inwat)
      BACKSPACE(Inwat)
      BACKSPACE(Inwat)
      BACKSPACE(Inwat)
      CALL inwdvb(Messfl, Wdmsfl, Fe, Inwat, i1, initfg, dsn)
      !        write(*,*) 'returned from inwdvb'
      !       put attribute for scenario name
      saind = 288
      salen = 8
      CALL cvarar(salen, Csen, salen, ostr1)
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put next attribute for constituent name
      saind = 289
      salen = 8
      CALL cvarar(salen, Ccon, salen, ostr1)
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put tstype
      saind = 1
      salen = 4
      CALL cvarar(salen, Ctype, salen, ostr1)
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put next attribute for location name
      saind = 290
      salen = 8
      CALL cvarar(salen, Cloc, salen, ostr1)
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put next attribute for station id
      saind = 2
      salen = 8
      CALL cvarar(salen, Id, salen, ostr1)
      CALL zipc(salen, blnk, ostr1(9))
      salen = 16
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put next attribute for station name
      saind = 45
      salen = 48
      CALL cvarar(salen, Name, salen, ostr1)
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       put site code
      saind = 44
      salen = 2
      CALL cvarar(salen, Csit, salen, ostr1)
      CALL zipc(salen, blnk, ostr1(3))
      salen = 4
      CALL wdbsac(Wdmsfl, dsn, Messfl, saind, salen, ostr1, Retcod)
      !       latdeg: latitude
      salen = 1
      saind = 8
      CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, Rval(1), Retcod)
      !       lngdeg: longitude
      saind = 9
      CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, Rval(2), Retcod)
      !       darea: total drainage area
      saind = 11
      CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, Rval(3), Retcod)
      !       datum: datum elevation
      saind = 264
      CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, Rval(5), Retcod)
      !       baseq: base discharge
      saind = 49
      CALL wdbsar(Wdmsfl, dsn, Messfl, saind, salen, Rval(7), Retcod)
      !       stfips: state code
      saind = 41
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(1), Retcod)
      !       dscode: district code
      saind = 42
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(2), Retcod)
      !       cocode: county code
      saind = 6
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(3), Retcod)
      !       hucode: hydrologic unit code
      saind = 4
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(4), Retcod)
      !       parmcd
      saind = 56
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(5), Retcod)
      !       statcd
      saind = 57
      CALL wdbsai(Wdmsfl, dsn, Messfl, saind, salen, Ival(6), Retcod)

      !       let time series directory know this data set exists
      CALL tsdsgn(Wdmsfl, dsn)
      Retcod = 0
   END IF

END SUBROUTINE watinp


SUBROUTINE wathed(Messfl, Inwat, Ival, Rval, Csite, Ctstyp, Cstaid, Cstanm)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Inwat
   INTEGER, DIMENSION(6) :: Ival
   REAL, DIMENSION(7) :: Rval
   CHARACTER(2), INTENT(OUT) :: Csite
   CHARACTER(4) :: Ctstyp
   CHARACTER(8), INTENT(OUT) :: Cstaid
   CHARACTER(48), INTENT(OUT) :: Cstanm
   !
   ! Local variable declarations
   !
   CHARACTER(80) :: ctxt80
   INTEGER :: i, iflag, parm, stat
   REAL, DIMENSION(3) :: ltlg
   CHARACTER(10) :: parmst
   REAL :: r
   CHARACTER(1), DIMENSION(4) :: tstype
   EXTERNAL carvar, cvwtat, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get the next data set header from the watstore file

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     INWAT  - watstore input file unit number
   !     IVAL   - integer array of attribute values
   !     RVAL   - real array of attribute values
   !     CSITE  - site code attribute
   !     CTSTYP - tstype attribute
   !     CSTAID - station id
   !     CSTANM - station name

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNAL + + +

   !     + + + END SPECIFICATIONS + + +

   !     write(99,*) 'in wathed with inwat ',inwat
   Csite = " "
   Cstaid = " "
   Cstanm = " "
   Ctstyp = " "
   r = 0.0
   CALL zipr(7, r, Rval)
   i = 0
   CALL zipi(6, i, Ival)
   iflag = 0

   !       read line of watstore file
   100 READ(Inwat, 99001, END=99999, ERR=99999) ctxt80

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(a80)
   !       write(99,*) 'read watstore line ',ctxt80
   IF (ctxt80(1:1) == "H") THEN
      !         this is a header line
      IF (ctxt80(17:22)/="      ") THEN
         !           latdeg: latitude
         READ(ctxt80(17:22), 99002, ERR=150) ltlg
         99002 FORMAT(3F2.0)
         Rval(1) = ltlg(1) + ltlg(2) / 60.0 + ltlg(3) / 3600.0
      END IF
      150 IF (ctxt80(23:29)/="       ") THEN
         !           lngdeg: longitude
         READ(ctxt80(23:29), 99003, ERR=200) ltlg
         99003 FORMAT(f3.0, 2F2.0)
         Rval(2) = ltlg(1) + ltlg(2) / 60.0 + ltlg(3) / 3600.0
      END IF
      200 IF (ctxt80(32:33)/="  ") THEN
         !           stfips: state code
         READ(ctxt80(32:33), 99004, ERR=250) i
         Ival(1) = i
      END IF
      250 IF (ctxt80(34:35)/="  ") THEN
         !           dscode: district code
         READ(ctxt80(34:35), 99004, ERR=300) i
         Ival(2) = i
      END IF
      300 IF (ctxt80(36:38)/="   ") THEN
         !           cocode: county code
         READ(ctxt80(36:38), 99005, ERR=350) i
         99005 FORMAT(i3)
         Ival(3) = i
      END IF
      !           siteco: site code
      350 IF (ctxt80(39:40)/="  ") Csite = ctxt80(39:40)
      IF (ctxt80(41:48)/="        ") THEN
         !           hucode: hydrologic unit code
         READ(ctxt80(41:48), 99006, ERR=400) i
         99006 FORMAT(i8)
         Ival(4) = i
      END IF
      400 IF (ctxt80(49:55)/="       ") THEN
         !           darea: total drainage area
         READ(ctxt80(49:55), 99007, ERR=450) r
         Rval(3) = r
      END IF
      450 IF (ctxt80(56:62)/="       ") THEN
         !           contda: contributing drainage area
         READ(ctxt80(56:62), 99007, ERR=500) r
         Rval(4) = r
      END IF
      500 IF (ctxt80(63:70)/="        ") THEN
         !           datum: datum elevation
         READ(ctxt80(63:70), 99008, ERR=550) r
         99008 FORMAT(f8.0)
         Rval(5) = r
      END IF
      550 IF (ctxt80(71:79)/="         ") THEN
         !           welldp: total well depth
         READ(ctxt80(71:79), 99009, ERR=600) r
         99009 FORMAT(f9.0)
         Rval(6) = r
      END IF
   END IF
   600 IF (ctxt80(1:1) == "y") THEN
      IF (ctxt80(17:23)/="       ") THEN
         !           baseq: base discharge
         READ(ctxt80(17:23), 99007, ERR=700) r
         Rval(7) = r
      END IF
   END IF
   700 IF (ctxt80(1:1) == "2") THEN
      IF (ctxt80(29:38)/="          ") THEN
         !           parmcd, statcd
         parmst = ctxt80(29:38)
         READ(parmst, 99010, ERR=800) parm, stat
         99010 FORMAT(2I5)
         Ival(5) = parm
         Ival(6) = stat
         CALL cvwtat(Messfl, parm, tstype(1))
         CALL carvar(4, tstype(1), 4, Ctstyp)
      END IF
   END IF
   800 IF (ctxt80(1:1) == "N") THEN
      !         this is a name line
      Cstaid = ctxt80(3:10)
      Cstanm = ctxt80(17:64)
      iflag = 1
   END IF
   !         need to get out of here
   IF (ctxt80(1:1) == "3" .AND. iflag == 1) RETURN
   GOTO 100
   99004 FORMAT(i2)
   99007 FORMAT(f7.0)

   99999 END SUBROUTINE wathed
