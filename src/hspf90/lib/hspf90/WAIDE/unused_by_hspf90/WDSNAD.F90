!

SUBROUTINE wdsnad(Wdmsfl, Dstype, Space, Dsnl, Dsn, Retc)
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dstype
   INTEGER, INTENT(IN) :: Space
   INTEGER, INTENT(INOUT) :: Dsnl
   INTEGER, INTENT(INOUT) :: Dsn
   INTEGER, INTENT(OUT) :: Retc
   !
   ! Local variable declarations
   !
   INTEGER :: exist, psa
   INTEGER, SAVE :: ndn, ndp, nsa, nsasp, nup
   INTEGER, EXTERNAL :: wdckdt
   EXTERNAL wdbcrl, wdlbax
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     This routine adds a dataset to a WDM file.  If the requested
   !     dataset DSN already exists, the first available dataset after
   !     DSNL is added.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - Fortran unit number of the WDM file
   !     DSTYPE - data-set type to be added
   !              1 - time series
   !              2 - table
   !     SPACE  - indicator flag for space allocation
   !              1 - default space
   !              2 - increased space for attributes and reduced
   !                  space for group pointers.  Allows for 100
   !                  search attributes with space of 130 and
   !                  pointers for 7 data groups.
   !     DSNL   - input - dataset number to start at if the input
   !              DSN already exists
   !              output - remains unchanged if DSN is available,
   !              otherwise, the dataset that was added
   !     DSN    - input - requested dataset number
   !              output - dataset added
   !     RETC   - return code
   !              0 - successful
   !              /=0 - unsuccessful

   !     + + + LOCAL VARIABLES + + +

   !     + + + FUNCTIONS + + +

   !     + + + EXTERNALS + + +

   !     + + + DATA INITIALIZATIONS + + +
   DATA ndn, nup, nsa, nsasp, ndp/1, 1, 100, 130, 7/

   !     NDN    - number of down pointers
   !     NUP    - number of up pointers
   !     NSA    - nusdmber of search attributes
   !     NSASP  - space for search attributes
   !     NDP    - number of group pointers

   !     + + + END SPECIFICATIONS + + +

   Retc = 0
   IF (Dsn > 0 .AND. Dsn <= 32000) THEN
      !       check to see if DSN exists
      exist = wdckdt(Wdmsfl, Dsn)
      !         DSN already exists, find new one
      IF (exist/=0) Dsn = 0
   END IF

   IF (Dsn <= 0 .OR. Dsn > 32000) THEN
      !       find an unused DSN
      Dsnl = Dsnl - 1
      IF (Dsnl < 0 .OR. Dsnl > 31999) Dsnl = 0
      Loop_1_1: DO
         Dsnl = Dsnl + 1
         exist = wdckdt(Wdmsfl, Dsnl)
         IF (exist == 0) THEN
            Dsn = Dsnl
            EXIT Loop_1_1
         END IF
      END DO Loop_1_1
   END IF

   IF (Space == 2) THEN
      !       increase space for attributes, reduce space for group pointers
      CALL wdlbax(Wdmsfl, Dsn, Dstype, ndn, nup, nsa, nsasp, ndp, psa)
   ELSE
      !       use default space allocation
      CALL wdbcrl(Wdmsfl, Dsn, Dstype, Retc)
   END IF

END SUBROUTINE wdsnad
