!

SUBROUTINE initat(Vers, Space, Time)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: IMXS = 13, RMXS = 1, CMXS = 3, IMXV = 6, RMXV = 7, CMXV = 4, MXVS = 3
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Vers
   INTEGER, INTENT(OUT), DIMENSION(5) :: Space
   INTEGER, INTENT(OUT), DIMENSION(7) :: Time
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3, MXVS), SAVE :: amxv
   INTEGER, DIMENSION(CMXV, MXVS), SAVE :: clen, cndx
   INTEGER, DIMENSION(CMXS), SAVE :: clens, cndxs
   CHARACTER(1), SAVE :: cmiss
   CHARACTER(6), DIMENSION(CMXV, MXVS), SAVE :: cnam
   CHARACTER(6), DIMENSION(CMXS), SAVE :: cnams
   INTEGER :: i, j, l, lpt
   INTEGER, SAVE :: imiss
   CHARACTER(6), DIMENSION(IMXV, MXVS), SAVE :: inam
   CHARACTER(6), DIMENSION(IMXS), SAVE :: inams
   INTEGER, DIMENSION(IMXV, MXVS), SAVE :: indx
   INTEGER, DIMENSION(IMXS), SAVE :: indxs
   REAL, SAVE :: rmiss
   CHARACTER(6), DIMENSION(RMXV, MXVS), SAVE :: rnam
   CHARACTER(6), DIMENSION(RMXS), SAVE :: rnams
   INTEGER, DIMENSION(RMXV, MXVS), SAVE :: rndx
   INTEGER, DIMENSION(RMXS), SAVE :: rndxs
   EXTERNAL copyi, zipc, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Initialize arrays for attribute identification.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     VERS   - identifier for additional attributes to be added
   !              0 - no additional attributes
   !              1 - additional attributes generally associated with
   !                  station header records
   !              2 - additional attributes generally associated with
   !                  basin characteristics
   !              3 - additional attributes generally associtated with
   !                  n-day records
   !     SPACE  - defaults for space allocation
   !              (1) - maximum number of attributes
   !              (2) - maximum space for attributes
   !              (3) - maximum number of data groups
   !              (4) - number of up pointers
   !              (5) - number of down pointers
   !     TIME   - defaults for time series attributes
   !              (1) - tcode      (5) - vbtime
   !              (2) - tgroup     (6) - tsbyr
   !              (3) - tsform     (7) - tsstep
   !              (4) - compfg

   !     + + + INCLUDES + + +

   !     + + + PARAMETERS + + +

   !     + + + DEFINITIONS + + +
   !     IMXS   - number of shared integer attributes
   !     RMXS   - number of shared real attributes
   !     CMXS   - number of shared character attributes
   !     IMXV   - maximum number of version specific integer attributes
   !     RMXV   - maximum number of version specific real attributes
   !     CMXV   - maximum number of version specific character attributes
   !     MXVS   - number of recognized versions

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   !          integer attributes, shared
   DATA inams, indxs/"TCODE ", "TGROUP", "TSFORM", "COMPFG", "VBTIME", "TSBYR ", "TSSTEP", &
         &"space3", "space4", "space5", "space1", "space2", "ISTAID", 17, 34, 84, 83, 85, 27, 33, 0&
         , &
         & 0, 0, 0, 0, 51/
   !          real and character attributes, shared (name, index, length)
   DATA rnams, cnams, rndxs, cndxs, clens/"TSFILL", "STAID ", "TSTYPE", "STANAM", 32, 2, 1, 45, &
         & 16, 4, 48/
   !           for each version, number of integer, real, & character
   DATA amxv/6, 7, 4, 2, 0, 1, 4, 4, 0/
   !          additional integer attributes (name, index)
   DATA inam, indx/"PARMCD", "STATCD", "STFIPS", "DSCODE", "COCODE", "HUCODE", "STFIPS", "DSCODE", &
         & 4*"      ", "PARMCD", "STATCD", "SEASBG", "SEASND", 2*"      ", 56, 57, 41, 42, 6, 4, 41&
         , 42, 4*0, &
         56, 57, 256, 257, 2*0/
   !          additional real attributes (name, index)
   DATA rnam, rndx/"LATDEG", "LNGDEG", "DAREA ", "CONTDA", "DATUM ", "WELLDP", "BASEQ ", &
         &7*"      ", "XSECLC", "DEPTH ", "LATDEG", "LNGDEG", 3*"      ", 8, 9, 11, 43, 264, 47, 49&
         ,&
         & 7*0, 258, 259, 8, 9, 3*0/
   !          additional character attributes (name, index, length)
   DATA cnam, cndx, clen/"SITECO", "AQTYPE", "GUCODE", "AGENCY", "AGENCY", 3*"      ", 4*"      ",&
         & 44, 48, 46, 40, 40, 3*0, 4*0, 4, 4, 8, 8, 8, 3*0, 4*0/
   !          missing value indicators for attributes
   DATA imiss, rmiss, cmiss/ -999, -999.0, " "/

   99002 FORMAT(//, " <-- initat:  aver =  ", i5, /, "              aimx =  ", i5, /, &
         &"              armx =  ", i5, /, "              acmx =  ", i5)
   99003 FORMAT(//, "              aindx:  ", 10I5, /, 22X, 9I5, /, "              arndx:  ", 8I5, &
         & /, "              acndx:  ", 7I5, /, "              aclen:  ", 7I5)
   99004 FORMAT(//, "              aival:  ", 5I10, /, 22X, 5I10, /, "                      ", 5I10&
         ,&
         & /, 22X, 4I10, /, "              arval:  ", 5F10.0, /, 22X, 3F10.0, /, &
         &"              acval:  ", 50A1, /22X, 42A1)

   !     + + + END SPECIFICATIONS + + +

   !     save version
   AVer = Vers
   !     set maximums for each shared atribute type
   AImx = IMXS
   ARmx = RMXS
   ACmx = CMXS

   !     initialize the arrays of indexes and length for shared attributes
   CALL copyi(AImx, indxs, AIndx)
   CALL copyi(ARmx, rndxs, ARndx)
   CALL copyi(ACmx, cndxs, ACndx)
   CALL copyi(ACmx, clens, AClen)

   !     initialize the names arrays for shared attributes
   DO i = 1, AImx
      READ(inams(i), 99001)(AIname(j, i), j = 1, 6)
   END DO
   DO i = 1, ARmx
      READ(rnams(i), 99001)(ARname(j, i), j = 1, 6)
   END DO
   DO i = 1, ACmx
      READ(cnams(i), 99001)(ACname(j, i), j = 1, 6)
   END DO

   IF (Vers > 0 .AND. Vers <= MXVS) THEN
      !       recognized version, add any version specific attributes
      IF (amxv(1, Vers) > 0) THEN
         !         additional integer attributes
         lpt = AImx + 1
         AImx = AImx + amxv(1, Vers)
         CALL copyi(amxv(1, Vers), indx(1, Vers), AIndx(lpt))
         i = 0
         DO l = lpt, AImx
            i = i + 1
            READ(inam(i, Vers), 99001)(AIname(j, l), j = 1, 6)
         END DO
      END IF
      IF (amxv(2, Vers) > 0) THEN
         !         additional real attributes
         lpt = ARmx + 1
         ARmx = ARmx + amxv(2, Vers)
         CALL copyi(amxv(2, Vers), rndx(1, Vers), ARndx(lpt))
         i = 0
         DO l = lpt, ARmx
            i = i + 1
            READ(rnam(i, Vers), 99001)(ARname(j, l), j = 1, 6)
         END DO
      END IF
      IF (amxv(3, Vers) > 0) THEN
         !         additional character attributes
         lpt = ACmx + 1
         ACmx = ACmx + amxv(3, Vers)
         CALL copyi(amxv(3, Vers), cndx(1, Vers), ACndx(lpt))
         CALL copyi(amxv(3, Vers), clen(1, Vers), AClen(lpt))
         i = 0
         DO l = lpt, ACmx
            i = i + 1
            READ(cnam(i, Vers), 99001)(ACname(j, l), j = 1, 6)
         END DO
      END IF
   END IF
   !     zero or blank out attribute values
   CALL zipi(AImx, imiss, AIval)
   CALL zipr(ARmx, rmiss, ARval)
   CALL zipc(ACLONG, cmiss, ACval)
   !     special cases
   !     tsfill
   ARval(1) = -99999.0
   !     space allocations
   i = 5
   CALL copyi(i, Space, AIval(8))
   !     time series attributes
   i = 7
   CALL copyi(i, Time, AIval(1))

   !     + + + INPUT FORMATS + + +
   99001 FORMAT(6A1)
   !     write (99,3001) aver, aimx, armx, acmx
   !     write (99,3002) aindx, arndx, acndx, aclen
   !     write (99,3003) aival, arval, acval

END SUBROUTINE initat


SUBROUTINE initms(Misval)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   REAL, INTENT(IN) :: Misval
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     change value to use for missing values.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MISVAL - value to use for missing data

   !     + + + INCLUDES + + +

   !     + + + END SPECIFICATIONS + + +

   !     tsfill
   ARval(1) = Misval

END SUBROUTINE initms


SUBROUTINE inatrb(Messfl, Fe, Wdmfl, Dsn, Ret)
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER, INTENT(IN) :: Fe
   INTEGER :: Wdmfl
   INTEGER :: Dsn
   INTEGER, INTENT(INOUT) :: Ret
   !
   ! Local variable declarations
   !
   INTEGER :: i, j, k, len, lna, retc
   INTEGER, EXTERNAL :: lenstr
   EXTERNAL wdbsac, wdbsai, wdbsar
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Adds attributes to a data set.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITION + + +
   !     MESSFL - Fortran unit number of the message file
   !     FE     - Fortran unit number of error file
   !     WDMFL  - Fortran unit number of the wdm file
   !     DSN    - data-set number for attributes
   !     RET   - return code

   !     + + + COMMONS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     RETC   - return code from putting attributes
   !               -81 - data set does not exist
   !              -101 - incorrect character value for attribute
   !              -102 - attribute already in data set
   !              -103 - no room in data set for attribute
   !              -104 - data present, can't update attribute
   !              -105 - attribute not allowed for this type data set
   !                     ignored, assumes that time attribute to table ds
   !              -108 - incorrect integer value for attribute
   !              -109 - incorrect real value for attribute

   !     + + + FUNCTIONS + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   99008 FORMAT(//, " --> inatrb:   dsn =  ", i5, /, "              aver =  ", i5, /, &
         &"              aimx =  ", i5, /, "              armx =  ", i5, /, &
         &"              acmx =  ", i5)
   99009 FORMAT(//, " <-- inatrb:  aver =  ", i5, /, "              aimx =  ", i5, /, &
         &"              armx =  ", i5, /, "              acmx =  ", i5)
   99010 FORMAT(//, "              aindx:  ", 10I5, /, 22X, 9I5, /, "              arndx:  ", 8I5, &
         & /, "              acndx:  ", 7I5, /, "              aclen:  ", 7I5)
   99011 FORMAT(//, "              aival:  ", 5I10, /, 22X, 5I10, /, "                      ", 5I10&
         ,&
         & /, 22X, 4I10, /, "              arval:  ", 5F10.0, /, 22X, 3F10.0, /, &
         &"              acval:  ", 50A1, /22X, 42A1)

   !     + + + END SPECIFICATIONS + + +

   !     write (99,3000) dsn, aver, aimx, armx, acmx
   !     write (99,3002) aindx, arndx, acndx, aclen
   !     write (99,3003) aival, arval, acval
   !     write out heading and dsn
   WRITE(Fe, 99001) Dsn

   !     + + + OUTPUT FORMATS + + +
   99001 FORMAT(//, 2X, "DSN", i6, ":    adding attributes", //, 2X, &
         "              Name    Value")

   Ret = 0
   IF (AImx > 0) THEN
      !       add integer attributes
      Ret = 0
      len = 1
      DO k = 1, AImx
         IF (AIval(k)/=-999 .AND. AIndx(k) > 0) THEN
            !           valid integer attribute
            CALL wdbsai(Wdmfl, Dsn, Messfl, AIndx(k), len, AIval(k), retc)
            IF (retc == 0) THEN
               !             document add
               WRITE(Fe, 99002)(AIname(j, k), j = 1, 6), AIval(k)
               99002 FORMAT(2X, "              ", 6A1, 2X, i10)
            ELSE IF (retc/=-105 .AND. retc/=-102 .AND. retc/=-104) THEN
               !             wrong ds type, assume time attribute with table data set
               !             already present or data present and can't update
               !             ignore the warning
               !             error in putting attribute
               WRITE(Fe, 99005)(AIname(j, k), j = 1, 6), retc, AIval(k)
               99005 FORMAT(2X, "    --->      ", 6A1, 2X, "return code = ", i4, ",  value = ", i10)
               Ret = Ret + 1
            END IF
            !PRH        looks like this is not needed
            !PRH            IF (RETC .NE. 0) THEN
            !PRHC             error adding attribute
            !PRH              RET = RET + 1
            !PRH            END IF
         END IF
      END DO
   END IF

   IF (ARmx > 0) THEN
      !       add real attributes
      len = 1
      DO k = 1, ARmx
         IF ((abs(ARval(k) + 999.0) > 0.0001 .AND. ARndx(k) > 0) .OR. ARndx(k) == 32) THEN
            !           valid real attribute (32 is tsfill)
            CALL wdbsar(Wdmfl, Dsn, Messfl, ARndx(k), len, ARval(k), retc)
            IF (retc == 0) THEN
               !             document add
               WRITE(Fe, 99003)(ARname(j, k), j = 1, 6), ARval(k)
               99003 FORMAT(2X, "              ", 6A1, 2X, g12.6)
            ELSE IF (retc/=-102 .AND. retc/=-104) THEN
               !             already present or data present and can't update
               !             ignore warning
               !             error in putting attribute
               WRITE(Fe, 99006)(ARname(j, k), j = 1, 6), retc, ARval(k)
               99006 FORMAT(2X, "    --->      ", 6A1, 2X, "return code = ", i4, ",  value = ", &
                     g12.6)
               Ret = Ret + 1
            END IF
         END IF
      END DO
   END IF

   IF (ACmx > 0) THEN
      !       add character attributes
      i = 1
      DO k = 1, ACmx
         len = AClen(k)
         IF (ACndx(k) > 0 .AND. len > 0) THEN
            !           attribute value could be here
            lna = lenstr(len, ACval(i))
         ELSE
            !           no attribute is defined
            lna = 0
         END IF
         IF (lna > 0) THEN
            !           attribute is present
            CALL wdbsac(Wdmfl, Dsn, Messfl, ACndx(k), len, ACval(i), retc)
            IF (retc == 0) THEN
               !             document add
               WRITE(Fe, 99004)(ACname(j, k), j = 1, 6), (ACval(j), j = i, i + len - 1)
               99004 FORMAT(2X, "              ", 6A1, 2X, 48A1)
            ELSE IF (retc == -101 .AND. ACval(i) == "n" .AND. ACval(i + 1) == "o" .AND. ACval(i + 2&
                  ) &
                     & == "n" .AND. ACval(i + 3) == "e") THEN
               !             invalid charater type is 'none', assume not defined & ignore
               Ret = Ret + 0
            ELSE IF (retc/=-102 .AND. retc/=-104) THEN
               !             already present or data present and can't update
               !             ignore the warning
               !             error in putting attribute
               WRITE(Fe, 99007)(ACname(j, k), j = 1, 6), retc, (ACval(j), j = i, i + len - 1)
               99007 FORMAT(2X, "    --->      ", 6A1, 2X, "return code = ", i4, ",  value = ", &
                     48A1)
               Ret = Ret + 1
            END IF
         END IF
         !         update position in attribute array
         i = i + len
      END DO
   END IF
   !     write (99,3001) aver, aimx, armx, acmx
   !     write (99,3002) aindx, arndx, acndx, aclen
   !     write (99,3003) aival, arval, acval

END SUBROUTINE inatrb


SUBROUTINE initax
   IMPLICIT NONE (TYPE, EXTERNAL)
   INCLUDE 'CATRIB.INC'
   !
   ! PARAMETER definitions
   !
   INTEGER, PARAMETER :: MXVS = 4
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(3, MXVS), SAVE :: amxv
   CHARACTER(1), SAVE :: blank
   INTEGER :: ipt, vers
   INTEGER, DIMENSION(3), SAVE :: ipta
   INTEGER, SAVE :: missi
   REAL, SAVE :: missr
   EXTERNAL zipc, zipi, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Initialize attribute values to no value.

   !     + + + INCLUDES + + +

   !     + + + PARAMETERS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + LOCAL DEFINITIONS + + +
   !     IPTA   - starting location in attribute value arrays for
   !              attributes that need to be initialized to none.
   !              (1) - integer, the first 12 integer attributes and
   !                    space allocations are not re-initialized.
   !              (2) - real, the first, tsfill, is not re-initialized
   !              (3) - character, the last, agency is not re-initialized
   !     AMXV   - number of integer, real and character attributes to
   !              be reinitialized for each attribute.  The version number
   !              is v:
   !              (1,v) - number of integer attributes
   !              (2,v) - number of real attributes
   !              (3,v) - total length of character attributess

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA missi, missr, blank/ -999, -999.0, " "/
   DATA ipta, amxv/13, 2, 1, 7, 7, 84, 3, 0, 68, 5, 4, 68, 1, 0, 68/
   99001 FORMAT(//, " --> initax:  aver =  ", i5, /, "              aimx =  ", i5, /, &
         &"              armx =  ", i5, /, "              acmx =  ", i5)
   99002 FORMAT(//, " <-- initax:  aver =  ", i5, /, "              aimx =  ", i5, /, &
         &"              armx =  ", i5, /, "              acmx =  ", i5)
   99003 FORMAT(//, "              aindx:  ", 10I5, /, 22X, 9I5, /, "              arndx:  ", 8I5, &
         & /, "              acndx:  ", 7I5, /, "              aclen:  ", 7I5)
   99004 FORMAT(//, "              aival:  ", 5I10, /, 22X, 5I10, /, "                      ", 5I10&
         ,&
         & /, 22X, 4I10, /, "              arval:  ", 5F10.0, /, 22X, 3F10.0, /, &
         &"              acval:  ", 50A1, /22X, 42A1)

   !     + + + END SPECIFICATIONS + + +

   !     write (99,3000) aver, aimx, armx, acmx
   !     write (99,3002) aindx, arndx, acndx, aclen
   !     write (99,3003) aival, arval, acval
   vers = AVer
   !       version is not recognized, default to mininum
   IF (vers < 1 .OR. vers > MXVS) vers = MXVS
   IF (amxv(1, vers) > 0) THEN
      !       integer attributes
      ipt = ipta(1)
      CALL zipi(amxv(1, vers), missi, AIval(ipt))
   END IF
   IF (amxv(2, vers) > 0) THEN
      !       real attributes
      ipt = ipta(2)
      CALL zipr(amxv(2, vers), missr, ARval(ipt))
   END IF
   IF (amxv(3, vers) > 0) THEN
      !       character attributes
      ipt = ipta(3)
      CALL zipc(amxv(3, vers), blank, ACval(ipt))
   END IF
   !     write (99,3001) aver, aimx, armx, acmx
   !     write (99,3002) aindx, arndx, acndx, aclen
   !     write (99,3003) aival, arval, acval

END SUBROUTINE initax
