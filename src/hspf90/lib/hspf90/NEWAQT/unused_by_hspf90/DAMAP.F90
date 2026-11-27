!

SUBROUTINE stalcl(Stafl, Stid, Lat, Lng)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPDT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Stafl
   INTEGER, INTENT(IN) :: Stid
   REAL, INTENT(OUT) :: Lat
   REAL, INTENT(OUT) :: Lng
   EXTERNAL starea
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine location of a station - lat/long

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     STAFL  - unit number of file containing station details
   !     STID   - station id
   !     LAT    - latitude of station
   !     LNG    - longitude of station

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     read info about this station
   CALL starea(Stafl, Stid, STASZE, STarec)

   Lat = STlat
   Lng = STlng

END SUBROUTINE stalcl


SUBROUTINE stalca(Stafl, Stid, Albx, Alby)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPDT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Stafl
   INTEGER, INTENT(IN) :: Stid
   INTEGER, INTENT(OUT) :: Albx
   INTEGER, INTENT(OUT) :: Alby
   EXTERNAL starea
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine location of a station - albers

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     STAFL  - unit number of file containing station details
   !     STID   - station id
   !     ALBX   - albers X coordinate
   !     ALBY   - albers Y coordinate

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     read info about this station
   CALL starea(Stafl, Stid, STASZE, STarec)

   Albx = STalbx
   Alby = STalby

END SUBROUTINE stalca


SUBROUTINE stattr(Stafl, Stid, Atcnt, Atid, Atval, Atrati)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPDT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Atcnt
   INTEGER :: Stafl
   INTEGER :: Stid
   INTEGER, INTENT(IN), DIMENSION(Atcnt) :: Atid
   REAL, INTENT(OUT), DIMENSION(Atcnt) :: Atval
   REAL, INTENT(OUT) :: Atrati
   EXTERNAL starea
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine real type attributes of a station

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     STAFL  - unit number of file containing station details
   !     STID   - station id
   !     ATCNT  - count of real attributes
   !     ATID   - ids of real attributes
   !     ATVAL  - values of real attributes
   !     ATRATI - ratio of first 2 attributes

   !     + + + COMMON BLOCKS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     save desired attributes
   STatid(1) = Atid(1)
   STatid(2) = Atid(2)

   !     read info about this station
   CALL starea(Stafl, Stid, STASZE, STarec)

   Atval(1) = STatvl(1)
   Atval(2) = STatvl(2)
   Atrati = STrati

END SUBROUTINE stattr


SUBROUTINE staprt(Expfl, Dspfg, Stafl, Irec, Brsfg, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, &
      & Ians, Ldevcd, Hancnt, Mkid, Mkx, Mky)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CMAPDT.INC'
   INCLUDE 'CSTAID.INC'
   INCLUDE 'PMXSEN.INC'
   INCLUDE 'PMESFL.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Popcnt
   INTEGER, INTENT(IN) :: Expfl
   INTEGER, INTENT(IN) :: Dspfg
   INTEGER :: Stafl
   INTEGER :: Irec
   INTEGER, INTENT(IN) :: Brsfg
   REAL :: Xyout
   REAL :: Tymin
   REAL :: Txmin
   INTEGER, DIMENSION(Popcnt) :: Optid
   CHARACTER(5), DIMENSION(Popcnt) :: Optnam
   INTEGER :: Ians
   INTEGER :: Ldevcd
   INTEGER :: Hancnt
   REAL, DIMENSION(*) :: Mkid
   REAL, DIMENSION(*) :: Mkx
   REAL, DIMENSION(*) :: Mky
   !
   ! Local variable declarations
   !
   INTEGER :: act, donfg, i, i0, i1, i78, im1, l, len, nmatch, sclu, sgrp
   CHARACTER(1), DIMENSION(1) :: bk
   CHARACTER(8), DIMENSION(10) :: connam, scennm
   CHARACTER(8) :: cons, loc, scen, tcons, tscen
   INTEGER, EXTERNAL :: lenstr
   CHARACTER(1), DIMENSION(78) :: obuff
   CHARACTER(78) :: ostr
   CHARACTER(8), DIMENSION(1) :: pthnam
   CHARACTER(20) :: scname
   CHARACTER(48) :: wndnam
   EXTERNAL clfdsn, clget, clput, gedopt, pmxcnw, sgscbf, starea, tsiden, zbldwr, zquiet, zwnset
   !
   ! End of declarations
   !

   !     routine to output a station summary to output device

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     EXPFL  - file unit to write summary to, 0 - dont write
   !     DSPFG  - output to screen flag: 1 - separate window, 0 - no
   !     STAFL  - unit number of file containing station details
   !     IREC   - station id code
   !     BRSFG  - browse flag: 1-go to browse screen from map click
   !     XYOUT  -
   !     TYMIN  - y min pos(WC)
   !     TXMIN  - x min pos(WC)
   !     POPCNT - number of active options
   !     OPTID  - array of option ids
   !     OPTNAM - array of option names
   !     IANS   - current option, zero to erase options
   !     HANCNT - count of handles in use
   !     MKID   - marker ID
   !     MKX    - marker X coord
   !     MKY    - marker Y coord
   !     LDEVCD - device code

   !     + + + COMMON BLOCKS + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIALBES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(ostr, obuff)

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNAL + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   i78 = 78
   im1 = -1
   bk(1) = " "

   IF (Stafl/=-1) THEN
      !       station summaries the old way, used in early expert system,
      !       read the station parms from the data base
      CALL starea(Stafl, Irec, STASZE, STarec)
      IF (STarec(1) > 0) THEN
         !         valid station, write out its details
         WRITE(ostr, 99001) Irec

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(" Dsn      :", i9)
         len = 78
         IF (Dspfg >= 1) THEN
            !           screen, initialize view
            scname = "Identify (MI)"
            CALL zwnset(scname)
            CALL zbldwr(len, obuff, i1, im1, donfg)
         END IF
         !           write to file
         IF (Expfl/=0) WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))

         WRITE(ostr, 99002) STista, (STinam(i), i = 1, 12)
         99002 FORMAT(" Station  :", i9, 6X, 12A4)
         IF (Dspfg >= 1) THEN
            CALL zbldwr(len, obuff, i0, im1, donfg)
            !           blank record
            CALL zbldwr(i1, bk, i0, im1, donfg)
         END IF
         IF (Expfl > 0) THEN
            WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))
            !           blank record
            WRITE(Expfl, 99007) bk
         END IF

         WRITE(ostr, 99003) SThuc
         99003 FORMAT(" Hucode   :", i9)
         IF (Dspfg >= 1) CALL zbldwr(len, obuff, i0, im1, donfg)
         IF (Expfl/=0) WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))

         WRITE(ostr, 99004) STsyr, STeyr, STcnt
         99004 FORMAT(" First Yr.:", i9, "   Last Yr.  : ", i9, "   # Years  :", i9)
         IF (Dspfg >= 1) THEN
            CALL zbldwr(len, obuff, i0, im1, donfg)
            !           blank record
            CALL zbldwr(i1, bk, i0, im1, donfg)
         END IF
         IF (Expfl/=0) THEN
            WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))
            !           blank record
            WRITE(Expfl, 99007) bk
         END IF

         IF (Dspfg >= 1) THEN
            !           write the whole thing
            IF (Dspfg == 1) THEN
               !             wait for user
               i = i0
            ELSE
               !             dont wait
               i = i1
            END IF
            CALL zbldwr(i0, bk, i0, i, donfg)
         END IF
         IF (Expfl/=0) THEN
            !           blank lines between dsns
            WRITE(Expfl, 99005)
            99005 FORMAT(////)
         END IF
      ELSE
         !         bad record check on
         WRITE(ostr, 99006) Irec
         99006 FORMAT(" BAD RECORD FOR STATION NUMBER", i5)
         len = lenstr(i78, obuff)
         IF (Dspfg >= 1) CALL zbldwr(len, obuff, i1, i0, donfg)
         IF (Expfl/=0) WRITE(Expfl, 99007)(obuff(i), i = 1, len)
      END IF

   ELSE IF (Stafl == -1) THEN
      !       scheme implemented for sen gen
      IF (Brsfg == 0) THEN
         !         old way of just identifying with a click
         !         find scenarios and constituents at this location
         CALL tsiden(LOcid(Irec), nmatch, connam, scennm)
         WRITE(99, *) "STANAM,IREC", STanam(Irec), Irec
         !         build location id, name line
         IF (STanam(Irec)/=" ") THEN
            !           station name exists
            WRITE(ostr, 99008) LOcid(Irec), STanam(Irec)
            99008 FORMAT(" ID: ", a8, "    Name: ", a40)
         ELSE
            !           station name does not exist
            WRITE(ostr, 99009) LOcid(Irec)
            99009 FORMAT(" ID: ", a8)
         END IF
         len = lenstr(i78, obuff)
         IF (Dspfg >= 1) THEN
            !           screen, initialize view
            scname = "Identify (MI)"
            CALL zwnset(scname)
            CALL zbldwr(i78, obuff, i1, im1, donfg)
         END IF
         !           write to file
         IF (Expfl/=0) WRITE(Expfl, 99007)(obuff(i), i = 1, len)

         !         blank line
         IF (Dspfg >= 1) CALL zbldwr(i1, bk, i0, im1, donfg)
         IF (Expfl > 0) WRITE(Expfl, 99007) bk

         !         build constituent/scenario table
         !         build table header
         WRITE(ostr, 99010)
         99010 FORMAT(" Constituent     Scenario ")
         IF (Dspfg >= 1) CALL zbldwr(i78, obuff, i0, im1, donfg)
         IF (Expfl > 0) WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))

         !         search for scenario/constituent pairs
         DO l = 1, nmatch
            !           build line of table
            WRITE(ostr, 99011) connam(l), scennm(l)
            99011 FORMAT(1X, a8, 8X, a8)
            IF (Dspfg >= 1) CALL zbldwr(i78, obuff, i0, im1, donfg)
            IF (Expfl > 0) WRITE(Expfl, 99007)(obuff(i), i = 1, lenstr(i78, obuff))
         END DO
         !         we are done
         IF (Dspfg >= 1) THEN
            !           aide screen instructions
            IF (Dspfg == 1) THEN
               !             wait for user
               i = i0
            ELSE
               !             dont wait
               i = i1
            END IF
            CALL zbldwr(i0, bk, i0, i, donfg)
         END IF
      ELSE IF (Brsfg == 1) THEN
         !         do browse screen to select available data sets
         IF (Dspfg >= 1) THEN
            !           do aide screen
            !           remove option identifiers
            CALL gedopt(i1, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, i0, Ldevcd, Hancnt, Mkid, &
                  & Mkx, Mky)
            !           set scenario, loc, cons for temp class
            CALL clget(i1, scen, loc, cons, act)
            tscen = scen
            tcons = cons
            scen = " "
            cons = " "
            CALL clput(i1, scen, LOcid(Irec), cons, i1)
            CALL clfdsn(i1)
            !           do browse screen
            pthnam(1) = " "
            sclu = 63
            CALL sgscbf(MESSFL, sclu, i1, pthnam)
            !           put original class back
            CALL clput(i1, tscen, loc, tcons, act)
            CALL clfdsn(i1)
            !           put message back on screen to use map window
            sclu = 52
            sgrp = 66
            wndnam = "Draw (MD) Status"
            CALL zwnset(wndnam)
            CALL pmxcnw(MESSFL, sclu, sgrp, 50, 1, 1, i)
            CALL zquiet
            !           display option identifiers
            CALL gedopt(i1, Xyout, Tymin, Txmin, Popcnt, Optid, Optnam, Ians, Ldevcd, Hancnt, &
                  & Mkid, Mkx, Mky)
         END IF
      END IF
   END IF
   99007 FORMAT(1X, 78A1)

END SUBROUTINE staprt


SUBROUTINE starea(Stafl, Stanum, Stasze, Starec)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         REAL64
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Stasze
   INTEGER :: Stafl
   INTEGER :: Stanum
   INTEGER, INTENT(INOUT), DIMENSION(Stasze) :: Starec
   !
   ! Local variable declarations
   !
   INTEGER :: albfg, drec, gpflg, i, i1, ia, ix, iy, j, retcod, saind
   REAL(KIND=REAL64) :: ax, ay, lx, ly
   INTEGER, DIMENSION(6) :: endat, stdat
   INTEGER, DIMENSION(1) :: iatt
   REAL :: ra, rtmp, rx, ry
   REAL, DIMENSION(1) :: rval
   CHARACTER(48) :: stanam
   CHARACTER(1), DIMENSION(48) :: stanm1
   EXTERNAL cllal1, wdbsgc, wdbsgi, wdbsgr, wtfndt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     determine details about a station from a WDM dataset label

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     STAFL  - unit number of file containing station details
   !     STANUM - station id
   !     STASZE - size of station buffer
   !     STAREC - station details record

   !     + + + LOCAL VARIABLES + + +

   !     + + + EQUIVALENCES + + +
   EQUIVALENCE(ix, rx), (iy, ry), (ia, ra), (stanm1, stanam)

   !     + + + EXTERNALS + + +

   !     + + + INTRINSICS + + +

   !     + + + END SPECIFICATIONS + + +

   i1 = 1

   !     dsn
   Starec(1) = Stanum

   !     start and end dates
   gpflg = 1
   CALL wtfndt(Stafl, Stanum, gpflg, drec, stdat, endat, retcod)

   Starec(2) = stdat(1)
   Starec(3) = endat(1)
   !     get attribute information for location
   !     Y first, try albers coord
   !     SAIND= 221
   !     CALL WDBSGR (STAFL,STANUM,SAIND,I1,
   !    O             RVAL,RETCOD)
   !     IF (RETCOD .EQ. 0) THEN
   !       save y
   !       STAREC(STASZE)= RVAL(1)
   !       albers X
   !       SAIND= 220
   !       CALL WDBSGR (STAFL,STANUM,SAIND,I1,
   !    O               RVAL,RETCOD)
   !     END IF
   !     use lat long, not albers coord
   retcod = 1
   IF (retcod == 0) THEN
      !       save x
      Starec(Stasze - 1) = rval(1)
      albfg = 1
      Starec(4) = -999.0
      Starec(5) = -999.0
   ELSE IF (retcod/=0) THEN
      albfg = 0
      !       derive lat (dms)
      saind = 54
      CALL wdbsgi(Stafl, Stanum, saind, i1, iatt, retcod)
      IF (retcod == 0) THEN
         !         attribute available
         i = iatt(1)
         !         seconds
         j = mod(i, 100)
         rtmp = float(j) / 3600.0
         i = (i - j) / 100
         !         minutes and seconds
         j = mod(i, 100)
         rtmp = rtmp + (float(j) / 60.0)
         i = (i - j) / 100
         rx = i + rtmp
      ELSE
         !         try decimal version
         saind = 8
         CALL wdbsgr(Stafl, Stanum, saind, i1, [rx], retcod)
      END IF
      Starec(4) = ix
      !       lng (dms)
      saind = 55
      CALL wdbsgi(Stafl, Stanum, saind, i1, iatt, retcod)
      IF (retcod == 0) THEN
         !         attribute available
         i = iatt(1)
         !         seconds
         j = mod(i, 100)
         rtmp = float(j) / 3600.0
         i = (i - j) / 100
         !         minutes and seconds
         j = mod(i, 100)
         rtmp = rtmp + (float(j) / 60.0)
         i = (i - j) / 100
         rx = i + rtmp
      ELSE
         !         try decimal version
         saind = 9
         CALL wdbsgr(Stafl, Stanum, saind, i1, [rx], retcod)
      END IF
      Starec(5) = ix
   END IF

   !     integer station id
   saind = 51
   CALL wdbsgi(Stafl, Stanum, saind, i1, iatt, retcod)
   Starec(6) = iatt(1)

   !     huc
   saind = 4
   CALL wdbsgi(Stafl, Stanum, saind, i1, iatt, retcod)
   Starec(7) = iatt(1)

   !     station name
   saind = 45
   i = 48
   CALL wdbsgc(Stafl, Stanum, saind, i, stanm1, retcod)
   READ(stanam, 99001)(Starec(i), i = 8, 17)

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(12A4)

   !     user spec attributes
   DO i = 1, 2
      saind = Starec(19 + i)
      IF (saind > 0) THEN
         !         need this attribute
         CALL wdbsgr(Stafl, Stanum, saind, i1, rval, retcod)
         ra = rval(1)
         Starec(21 + i) = ia
      ELSE
         !         dont need it
         ra = 0.0
         Starec(21 + i) = ia
      END IF
   END DO

   !     ratio of attributes
   ix = Starec(22)
   iy = Starec(23)
   IF (abs(ry) > 1.0E-6) THEN
      !       ratio ok
      ra = rx / ry
   ELSE
      !       no ratio available
      ra = 0.0
   END IF
   !     save ratio
   Starec(24) = ia

   !     length of record
   Starec(Stasze - 2) = endat(1) - stdat(1) + 1

   IF (albfg == 0) THEN
      !       add albers coordinate calcs here
      iy = Starec(5)
      ix = Starec(4)
      ly = -ry
      lx = rx
      CALL cllal1(lx, ly, ax, ay)
      !       x
      Starec(Stasze - 1) = ax
      !       y
      Starec(Stasze) = ay
   END IF

END SUBROUTINE starea


SUBROUTINE mapspa(Mapbrd, Nsta, Wdmsfl, Staid, Rlat, Rlng, Sxmin, Sxmax, Symin, Symax)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nsta
   INTEGER, INTENT(IN) :: Mapbrd
   INTEGER :: Wdmsfl
   INTEGER, DIMENSION(Nsta) :: Staid
   REAL, INTENT(INOUT), DIMENSION(2) :: Rlat
   REAL, INTENT(INOUT), DIMENSION(2) :: Rlng
   REAL :: Sxmin
   REAL :: Sxmax
   REAL :: Symin
   REAL :: Symax
   !
   ! Local variable declarations
   !
   INTEGER :: i
   REAL :: lat, lng, rtmp
   EXTERNAL cllabx, stalcl
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     calculate the space for map based on specified border type

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MAPBRD - map border type
   !              1-USA,2-latlng,3-hydro region,4-state,5-local
   !     NSTA   - number of stations found
   !     WDMSFL - unit number of file containing stations with attr to map
   !     STAID  - id's of stations selected
   !     RLAT   - border latitude array - min, max
   !     RLNG   - border longitude array - min, max
   !     SXMIN  - x min - albers meters
   !     SXMAX  - x max - albers meters
   !     SYMIN  - y min - albers meters
   !     SYMAX  - y max - albers meters

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Mapbrd == 1) THEN
      !       whole usa
      Sxmin = -2500000.0
      Sxmax = 2500000.0
      Symin = 0.0
      Symax = 3300000.0
   ELSE IF (Mapbrd == 2) THEN
      !       lat, long: calc albers ranges
      CALL cllabx(Rlat, Rlng, Sxmin, Sxmax, Symin, Symax)
   ELSE IF (Mapbrd == 3) THEN
      !       region: calc albers ranges
      CALL cllabx(Rlat, Rlng, Sxmin, Sxmax, Symin, Symax)
   ELSE IF (Mapbrd == 4) THEN
      !       state (not implemented)
      !       whole usa
      Sxmin = -2500000.0
      Sxmax = 2500000.0
      Symin = 0.0
      Symax = 3300000.0
   ELSE IF (Mapbrd == 5) THEN
      !       area around stations
      Rlat(1) = 90.0
      Rlat(2) = 0.0
      Rlng(1) = 180.0
      Rlng(2) = 60.0
      DO i = 1, Nsta
         !         get lat and lng of station
         CALL stalcl(Wdmsfl, Staid(i), lat, lng)
         IF (lat >= -90.0) THEN
            !             new max lat
            IF (lat > Rlat(2)) Rlat(2) = lat
            !             new min lat
            IF (lat < Rlat(1)) Rlat(1) = lat
            !             new max long
            IF (lng > Rlng(2)) Rlng(2) = lng
            !             new min long
            IF (lng < Rlng(1)) Rlng(1) = lng
         END IF
      END DO
      !       need border for map
      rtmp = (Rlat(2) - Rlat(1)) / 10.0
      Rlat(1) = Rlat(1) - 2 * rtmp
      Rlat(2) = Rlat(2) + rtmp
      rtmp = (Rlng(2) - Rlng(1)) / 10.0
      Rlng(1) = Rlng(1) - rtmp
      Rlng(2) = Rlng(2) + rtmp
      CALL cllabx(Rlat, Rlng, Sxmin, Sxmax, Symin, Symax)
   END IF

   WRITE(99, *) "MAPSPA:MAPBRD,RLAT,RLNG:", Mapbrd, Rlat, Rlng

END SUBROUTINE mapspa


SUBROUTINE stacom(Nloc, Lcname, Clocid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CSTAID.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Nloc
   CHARACTER(40), INTENT(IN), DIMENSION(Nloc) :: Lcname
   CHARACTER(8), INTENT(IN), DIMENSION(Nloc) :: Clocid
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     put location info into common for use building sta summaries

   !     + + + DUMMY ARGUMENTS + + +
   !      INTEGER       NSEN,NCON,CONID(NCON)
   !      CHARACTER*16  CONNAM(NCON)
   !      CHARACTER*10  SENNAM(NSEN)

   !     + + + ARGUMENT DEFINITIONS + + +
   !     NLOC   - number of map locations
   !     LCNAME - array of location names for map stations
   !     CLOCID - array of short location names

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   !      XNSEN = NSEN
   !      XNCON = NCON

   DO i = 1, Nloc
      STanam(i) = Lcname(i)
      LOcid(i) = Clocid(i)
   END DO

   !      DO 20 I = 1,NSEN
   !        XSENNM(I) = SENNAM(I)
   ! 20   CONTINUE

   !      DO 40 I = 1,NCON
   !        XCONNM(I) = CONNAM(I)
   !        XCONID(I) = CONID(I)
   ! 40   CONTINUE

END SUBROUTINE stacom
