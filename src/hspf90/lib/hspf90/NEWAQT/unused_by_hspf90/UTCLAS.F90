!

SUBROUTINE clinit
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'

   !     + + + PURPOSE + + +
   !     initialize class data structure

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   NClas = 0

END SUBROUTINE clinit


SUBROUTINE clcnt(Ccnt)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT) :: Ccnt
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     return number of classes

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CCNT  - number of classes

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ccnt = NClas

END SUBROUTINE clcnt


SUBROUTINE cladd(Clbid, Clid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clbid
   INTEGER, INTENT(INOUT) :: Clid
   !
   ! Local variable declarations
   !
   INTEGER :: i
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     add a new class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLBID - class base id - default values for new class
   !     CLID  - identifier of new class

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   Clid = NClas + 1
   IF (Clid <= MXCLAS) THEN
      !       room for a new class
      IF (Clbid > 0 .AND. Clbid <= NClas) THEN
         !         use base for class defaults
         CSen(Clid) = CSen(Clbid)
         CLoc(Clid) = CLoc(Clbid)
         CCon(Clid) = CCon(Clbid)
         CAct(Clid) = CAct(Clbid)
         CSym(Clid) = CSym(Clbid)
         CCun(Clid) = CCun(Clbid)
         CCsl(Clid) = CCsl(Clbid)
         CMsize(Clid) = CMsize(Clbid)
         CDsnct(Clid) = CDsnct(Clbid)
         CAdsnc(Clid) = CAdsnc(Clbid)
         CLocct(Clid) = CLocct(Clbid)
         DO i = 1, CDsnct(Clid)
            CDsn(i, Clid) = CDsn(i, Clbid)
         END DO
      ELSE
         !         general defaults
         CSen(Clid) = "        "
         CLoc(Clid) = "        "
         CCon(Clid) = "        "
         CAct(Clid) = 1
         CSym(Clid) = 1
         CCun(Clid) = 1
         CCsl(Clid) = 2
         CMsize(Clid) = 1.0
         CDsnct(Clid) = 0
         CAdsnc(Clid) = 0
         CLocct(Clid) = 0
      END IF
      !       update number of classes
      NClas = Clid
   ELSE
      !       no room
      Clid = 0
   END IF

END SUBROUTINE cladd


SUBROUTINE cldel(Cldid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Cldid
   !
   ! Local variable declarations
   !
   INTEGER :: i, id
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     delete a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLDID - class id to delete

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Cldid > 0) THEN
      !       the class exists to delete
      IF (Cldid < NClas) THEN
         !         move later classes
         DO id = Cldid, NClas - 1
            CSen(id) = CSen(id + 1)
            CLoc(id) = CLoc(id + 1)
            CCon(id) = CCon(id + 1)
            CAct(id) = CAct(id + 1)
            CSym(id) = CSym(id + 1)
            CCun(id) = CCun(id + 1)
            CCsl(id) = CCsl(id + 1)
            CMsize(id) = CMsize(id + 1)
            CDsnct(id) = CDsnct(id + 1)
            CAdsnc(id) = CAdsnc(id + 1)
            CLocct(id) = CLocct(id + 1)
            DO i = 1, CDsnct(id)
               CDsn(i, id) = CDsn(i, id + 1)
            END DO
         END DO
      END IF
      !       update number of classes
      NClas = NClas - 1
   END IF

END SUBROUTINE cldel


SUBROUTINE clput(Clid, Sen, Loc, Con, Act)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   CHARACTER(8), INTENT(IN) :: Sen
   CHARACTER(8), INTENT(IN) :: Loc
   CHARACTER(8), INTENT(IN) :: Con
   INTEGER, INTENT(IN) :: Act
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     update general info in a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLID   - class id to update
   !     SEN    - class senerio
   !     LOC    - class location
   !     CON    - class constituent
   !     ACT    - class active flag(1-active)

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       the class exists to update
      CSen(Clid) = Sen
      CLoc(Clid) = Loc
      CCon(Clid) = Con
      CAct(Clid) = Act
   END IF

END SUBROUTINE clput


SUBROUTINE clputg(Clid, Sym, Unsl, Selc, Msize)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   INTEGER, INTENT(IN) :: Sym
   INTEGER, INTENT(IN) :: Unsl
   INTEGER, INTENT(IN) :: Selc
   REAL, INTENT(IN) :: Msize
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     update map info in a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLID   - class id to update
   !     SYM    - class map symbol
   !     UNSL   - class unselect color
   !     SELC   - class select color
   !     MSIZE  - marker size

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       the class exists to update
      CSym(Clid) = Sym
      CCun(Clid) = Unsl
      CCsl(Clid) = Selc
      CMsize(Clid) = Msize
   END IF

END SUBROUTINE clputg


SUBROUTINE clget(Clid, Sen, Loc, Con, Act)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   CHARACTER(8), INTENT(OUT) :: Sen
   CHARACTER(8), INTENT(OUT) :: Loc
   CHARACTER(8), INTENT(OUT) :: Con
   INTEGER, INTENT(OUT) :: Act
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get general info about a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLID   - class id to get info about
   !     SEN    - class senerio
   !     LOC    - class location
   !     CON    - class constituent
   !     ACT    - class active flag(1-active)

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       the class exists
      Sen = CSen(Clid)
      Loc = CLoc(Clid)
      Con = CCon(Clid)
      Act = CAct(Clid)
   ELSE
      Sen = " "
      Loc = " "
      Con = " "
      Act = 0
   END IF

END SUBROUTINE clget


SUBROUTINE clgetg(Clid, Sym, Unsl, Selc, Msize)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   INTEGER, INTENT(OUT) :: Sym
   INTEGER, INTENT(OUT) :: Unsl
   INTEGER, INTENT(OUT) :: Selc
   REAL, INTENT(OUT) :: Msize
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get map info about a class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     CLID   - class id to update
   !     SYM    - class map symbol
   !     UNSL   - class unselect color
   !     SELC   - class select color
   !     MSIZE  - class marker size

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       the class exists
      Sym = CSym(Clid)
      Unsl = CCun(Clid)
      Selc = CCsl(Clid)
      Msize = CMsize(Clid)
   ELSE
      Sym = 1
      Unsl = 1
      Selc = 1
      Msize = 1.0
   END IF

END SUBROUTINE clgetg


SUBROUTINE clfdsn(Clid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   !
   ! Local variable declarations
   !
   INTEGER, DIMENSION(500) :: dlocid
   INTEGER :: dsn, dsnact, dsncnt, dsnloc, ipos, itmp
   EXTERNAL tsdsac, tsdslc, tsdsm, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     identify datasets meeting specs in defined class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CLID    - class id number to find datasets for

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       valid class, set specs
      CALL tsespc(CSen(Clid), CLoc(Clid), CCon(Clid))
      dsncnt = 0
      dsnact = 0
      dsnloc = 0
      dsn = 0
      Loop_1_2: DO

         dsn = dsn + 1
         CALL tsdsm(dsn)
         IF (dsn > 0) THEN
            !           save dsn
            dsncnt = dsncnt + 1
            CDsn(dsncnt, Clid) = dsn
            !           active?
            CALL tsdsac(dsn, itmp)
            !             it is active
            IF (itmp == 1) dsnact = dsnact + 1
            !           location
            CALL tsdslc(dsn, itmp)
            IF (dsnloc == 0) THEN
               !             first location
               dsnloc = 1
               dlocid(dsnloc) = itmp
            ELSE
               !             already have it?
               ipos = 0
               Loop_2_1: DO
                  ipos = ipos + 1
                  !                 already have it
                  IF (dlocid(ipos) == itmp) itmp = 0
                  IF (ipos >= dsnloc .OR. itmp <= 0) THEN

                     IF (itmp > 0) THEN
                        !               new one
                        dsnloc = dsnloc + 1
                        dlocid(dsnloc) = itmp
                     END IF
                     EXIT Loop_2_1
                  END IF
               END DO Loop_2_1
            END IF
         ELSE
            !           no more meet
            dsn = MXTS
         END IF
         IF (dsn >= MXTS) THEN
            !       save dsn count
            CDsnct(Clid) = dsncnt
            CAdsnc(Clid) = dsnact
            CLocct(Clid) = dsnloc
            EXIT Loop_1_2
         END IF
      END DO Loop_1_2
   END IF

END SUBROUTINE clfdsn


SUBROUTINE clsdsn(Clid, Nloc, Ndsn, Nadsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Clid
   INTEGER, INTENT(OUT) :: Nloc
   INTEGER, INTENT(OUT) :: Ndsn
   INTEGER, INTENT(OUT) :: Nadsn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     summarize datasets in defined class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CLID    - class id number to find datasets for
   !     NLOC    - number of locations
   !     NDSN    - number of datasets
   !     NADSN   - number of active datasets

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       valid class
      Nloc = CLocct(Clid)
      Ndsn = CDsnct(Clid)
      Nadsn = CAdsnc(Clid)
   ELSE
      !       bad class
      Nloc = 0
      Ndsn = 0
      Nadsn = 0
   END IF

END SUBROUTINE clsdsn


SUBROUTINE clactq(Clid)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(INOUT) :: Clid
   !
   ! Local variable declarations
   !
   INTEGER :: donfg
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     identify next active class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CLID    - class id to start looking for active from

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + END SPECIFICATIONS + + +

   donfg = 0

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      Loop_1_1: DO
         !       may have an active class
         IF (CAct(Clid) == 1) THEN
            !           active
            donfg = 1
         ELSE
            !           not active, try next
            Clid = Clid + 1
         END IF
         IF (donfg/=0 .OR. Clid > NClas) EXIT Loop_1_1
      END DO Loop_1_1
   END IF

   !       no active class
   IF (donfg == 0) Clid = 0

END SUBROUTINE clactq


SUBROUTINE clgdsn(Clid, Mxdsn, Istat, Ndsn, Dsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Mxdsn
   INTEGER, INTENT(IN) :: Clid
   INTEGER, INTENT(IN) :: Istat
   INTEGER, INTENT(INOUT) :: Ndsn
   INTEGER, INTENT(OUT), DIMENSION(Mxdsn) :: Dsn
   !
   ! Local variable declarations
   !
   INTEGER :: itmp, j
   EXTERNAL tsdsac
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     datasets in specified class

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     CLID    - class id number to find datasets for
   !     MXDSN   - max number of datasets to return
   !     ISTAT   - accept datasets with status >= this
   !     NDSN    - number of datasets
   !     DSN     - array of dataset numbers

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     assume no valid datasets
   Ndsn = 0

   IF (Clid > 0 .AND. Clid <= NClas) THEN
      !       valid class
      IF (CDsnct(Clid) > 0) THEN
         !         some datasets to check
         j = 0
         Loop_1_1: DO
            j = j + 1
            !           active?
            CALL tsdsac(CDsn(j, Clid), itmp)
            IF (itmp >= Istat) THEN
               !             need this one
               Ndsn = Ndsn + 1
               Dsn(Ndsn) = CDsn(j, Clid)
            END IF
            IF (Ndsn >= Mxdsn .OR. j >= CDsnct(Clid)) EXIT Loop_1_1
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE clgdsn


SUBROUTINE gtcdsn(Tsid, Clasid, Ldsn)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Tsid
   INTEGER, INTENT(IN) :: Clasid
   INTEGER, INTENT(OUT) :: Ldsn
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     get data set number from array of data sets in each class
   !     (get the dsn of the xth data set in the yth class)

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     TSID   - order number of data set desired
   !     CLASID - class number desired
   !     LDSN   - data set number

   !     + + + COMMON BLOCKS + + +

   !     + + + END SPECIFICATIONS + + +

   Ldsn = CDsn(Tsid, Clasid)

END SUBROUTINE gtcdsn


SUBROUTINE cleset(Sennam, Locnam)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'CCLAS.INC'
   !
   ! Dummy argument declarations
   !
   CHARACTER(8), INTENT(IN) :: Sennam
   CHARACTER(8) :: Locnam
   !
   ! Local variable declarations
   !
   CHARACTER(8) :: blnk
   INTEGER :: dsn, i, i0, i1, selfg
   EXTERNAL cladd, clfdsn, clinit, tsdsas, tsdsm, tsespc
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     set classes for expert system

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     SENNAM - active scenario name
   !     LOCNAM - active location name

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   i0 = 0
   i1 = 1
   blnk = " "

   IF (NClas > 0) THEN
      !       have some classes, see if any are active
      selfg = 0
      DO i = 1, NClas
         IF (CAct(i) == 1) THEN
            !           this class is active
            !             some selected data sets in this class
            IF (CAdsnc(i) > 0) selfg = 1
         END IF
      END DO
      !         no selected data sets in active classes, initialize
      IF (selfg == 0) CALL clinit
   END IF

   IF (NClas == 0) THEN
      !       set up classes for hspexp
      CALL cladd(i0, i)
      CALL cladd(i0, i)
      CALL cladd(i0, i)
      !       first class all-all-all
      !       second class obs-flow-all
      CSen(2) = "OBSERVED"
      CCon(2) = "FLOW"
      !       third class sim-flow-all
      CSen(3) = Sennam
      CCon(3) = "FLOW"
      !       select all flow at current loc
      CALL tsespc(blnk, Locnam, CCon(3))
      dsn = 0
      Loop_1_1: DO
         dsn = dsn + 1
         CALL tsdsm(dsn)
         !           found a data set, mark it selected
         IF (dsn > 0) CALL tsdsas(dsn, i1)
         IF (dsn <= 0) THEN
            !       set selected data sets
            DO i = 1, 3
               CALL clfdsn(i)
            END DO
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

END SUBROUTINE cleset
