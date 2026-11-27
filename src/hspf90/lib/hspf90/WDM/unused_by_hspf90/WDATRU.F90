!

SUBROUTINE indsfn(Wdmfl, Dstype, Tstype, Staid, Istaid, Tsstep, Tcode, Dsnmax, Dsnfnd, Dsnknt)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Dsnmax
   INTEGER :: Wdmfl
   INTEGER :: Dstype
   CHARACTER(1), DIMENSION(4) :: Tstype
   CHARACTER(1), DIMENSION(16) :: Staid
   INTEGER, INTENT(IN) :: Istaid
   INTEGER, INTENT(IN) :: Tsstep
   INTEGER, INTENT(IN) :: Tcode
   INTEGER, DIMENSION(Dsnmax) :: Dsnfnd
   INTEGER :: Dsnknt
   !
   ! Local variable declarations
   !
   CHARACTER(20) :: code
   INTEGER :: dsnful, i, ipc, ipn, ipt, lck, len, sacnt
   INTEGER, SAVE :: dsnrmn, dsnrmx, zero
   INTEGER, EXTERNAL :: lenstr
   INTEGER, DIMENSION(5) :: sabeg, saimn, saimx, saind, salen, satyp
   INTEGER, DIMENSION(5), SAVE :: sacond, saor
   REAL, DIMENSION(5), SAVE :: sarmn, sarmx
   INTEGER(KIND=INT32), DIMENSION(30) :: saval
   INTEGER(KIND=INT32), SAVE :: zero4
   EXTERNAL wdfnds, zipi
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Identify the data sets that have the specified attributes.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMFL  - Fortran unit number of the wdm file
   !  DSTYPE - type of data set to be found
   !  TSTYPE - attribute containing a 4-character desciption
   !  STAID  - station id attribute, 16-character alpha-numeric
   !  ISTAID - integer station id
   !  TSSTEP - time step attribute, not used if DSTYPE is not 1
   !  TCODE  - time code attribute, used if DSTYPE = 1
   !  DSNMAX - maximum number of data sets to be found
   !  DSNFND - array of data set that were found
   !  DSNKNT - number of data sets found

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + DATA INITIALZATIONS + + +
   DATA sacond, saor, dsnrmn, dsnrmx, zero, zero4, sarmn, sarmx/5*1, 5*0, 1, 32000, 0, 0, 5*0.0, &
         & 5*0.0/

   !  + + + END SPECIFICATIONS + + +

   !  initialize pointers, counters, and arrays
   ipt = 0
   ipc = 0
   ipn = 0
   len = 5
   CALL zipi(len, zero, saind)
   CALL zipi(len, zero, satyp)
   CALL zipi(len, zero, sabeg)
   CALL zipi(len, zero, salen)
   CALL zipi(len, zero, saimn)
   CALL zipi(len, zero, saimx)
   len = 30
   CALL zipi(len, zero4, saval)
   CALL zipi(Dsnmax, zero, Dsnfnd)
   Dsnknt = 0
   dsnful = 0

   WRITE(code, 99002) Tstype, Staid

   !  + + + OUTPUT FORMATS + + +
   99002 FORMAT(80A1)
   !  is there a TSTYPE available?
   len = 4
   lck = lenstr(len, Tstype)
   IF (lck > 0) THEN
      !     look for matching tstype
      ipt = ipt + 1
      ipc = ipn + 1
      ipn = ipn + 1
      saind(ipt) = 1
      satyp(ipt) = 3
      salen(ipt) = 4
      sabeg(ipt) = ipc
      READ(code(1:4), 99001) saval(ipc)
   END IF
   !  is there a STAID available
   len = 16
   lck = lenstr(len, Staid)
   IF (lck > 0) THEN
      !     look for a matching staid
      ipt = ipt + 1
      ipc = ipn + 1
      ipn = ipn + 4
      saind(ipt) = 2
      satyp(ipt) = 3
      salen(ipt) = 16
      sabeg(ipt) = ipc
      READ(code(5:20), 99001)(saval(i), i = ipc, ipn)
   END IF

   IF (Istaid/=0) THEN
      !     integer station id
      ipt = ipt + 1
      saind(ipt) = 51
      satyp(ipt) = 1
      salen(ipt) = 1
      sabeg(ipt) = ipt
      saimn(ipt) = Istaid
      saimx(ipt) = Istaid
   END IF

   IF (Dstype == 1) THEN
      !     include time step and time units
      IF (Tcode > 0 .AND. Tcode < 7) THEN
         !        valid tcode
         ipt = ipt + 1
         saind(ipt) = 17
         satyp(ipt) = 1
         salen(ipt) = 1
         saimn(ipt) = Tcode
         saimx(ipt) = Tcode
      END IF
      IF (Tsstep > 0 .AND. Tsstep <= 1440) THEN
         !        valid time step
         ipt = ipt + 1
         saind(ipt) = 33
         satyp(ipt) = 1
         salen(ipt) = 1
         saimn(ipt) = Tsstep
         saimx(ipt) = Tsstep
      END IF
   END IF

   sacnt = ipt
   saor(1) = sacnt

   !  find data sets
   CALL wdfnds(Wdmfl, Dstype, sacnt, saind, satyp, sabeg, saval, salen, saimn, saimx, sarmn, &
         & sarmx, sacond, saor, Dsnmax, dsnrmn, dsnrmx, Dsnfnd, Dsnknt, dsnful)

   !  + + + INPUT FORMATS + + +
   99001 FORMAT(20A4)

END SUBROUTINE indsfn


SUBROUTINE wdbsgl(Wdmsfl, Dsn, Lat, Lng, Retcod)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   REAL, INTENT(OUT) :: Lat
   REAL, INTENT(OUT) :: Lng
   INTEGER, INTENT(OUT) :: Retcod
   !
   ! Local variable declarations
   !
   REAL, EXTERNAL :: cnvtdg
   INTEGER :: indx, latdms, len, lngdms, retc
   INTEGER, DIMENSION(1) :: ival
   REAL :: latdeg, lngdeg
   REAL, DIMENSION(1) :: rval
   EXTERNAL wdbsgi, wdbsgr
   !
   ! End of declarations
   !

   !  + + + PURPOSE + + +
   !  Retrieve latitude and longitude from a wdm data set.  The
   !  subroutine will first attempt to retrieve decimal degrees from
   !  attributes LATDEG (54) and LNGDEG (55).  If there is a problem
   !  with either LATDEG or LNGDEG, the program will look for
   !  attributes LATDMS (8) and LNGDMS (9) and convert them to
   !  decimal degrees.  If there is a problem with either LATDMS or
   !  LNGDMS, the program will look for attributes LATCTR (96) and
   !  LNGCTR (97).  If none of these attributes are present, the
   !  program will return 0.0 for LAT and LNG and the RETCOD from
   !  the attribute retrieval that failed.

   !  + + + HISTORY + + +
   !  kmf - Nov 26, 1996

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of the wdm file
   !  DSN    - data set in wdm
   !  LAT    - latitude, in decimal degrees
   !  LNG    - longitude, in decimal degrees
   !  RETCOD - return code
   !  0 - attribute value returned
   !  -81 - data set does not exist
   !  -107 - attribute not present on this data set

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + END SPECIFICATIONS + + +

   len = 1

   !  look for latitude in decimal degree
   indx = 8
   CALL wdbsgr(Wdmsfl, Dsn, indx, len, rval, retc)
   latdeg = rval(1)
   IF (retc == 0) THEN
      !     found latitude, get longitude in decimal degree
      indx = 9
      CALL wdbsgr(Wdmsfl, Dsn, indx, len, rval, retc)
      lngdeg = rval(1)
   END IF
   IF (retc == 0) THEN
      !     successfully retrieved lat & long in decimal degrees
      Lat = latdeg
      Lng = lngdeg
      Retcod = 0
   ELSE
      !     problem retrieving lat/lng in decimal degrees, try dddmmss
      indx = 54
      CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
      latdms = ival(1)
      IF (retc == 0) THEN
         !        found latitude, get longitude in dddmmss
         indx = 55
         CALL wdbsgi(Wdmsfl, Dsn, indx, len, ival, retc)
         lngdms = ival(1)
      END IF
      IF (retc == 0) THEN
         !        successfully retrieved lat & long in dddmmss, convert
         Lat = cnvtdg(latdms)
         Lng = cnvtdg(lngdms)
         Retcod = 0
      ELSE
         !        last chance, look for center lat & long, decimal degrees
         indx = 96
         CALL wdbsgr(Wdmsfl, Dsn, indx, len, rval, retc)
         latdeg = rval(1)
         IF (retc == 0) THEN
            !           found center lat, get long in decimal degrees
            indx = 97
            CALL wdbsgr(Wdmsfl, Dsn, indx, len, rval, retc)
            lngdeg = rval(1)
         END IF
         IF (retc == 0) THEN
            !           successfully retrieved center lat & long
            Lat = latdeg
            Lng = lngdeg
            Retcod = 0
         ELSE
            !           unable to retieve any lat & long, return 0.0
            Lat = 0.0
            Lng = 0.0
            Retcod = retc
         END IF
      END IF
   END IF

END SUBROUTINE wdbsgl
