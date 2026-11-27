!
SUBROUTINE prwmxo(Messfl, Wdmsfl, Dsn, Ltbnam, Ltbind, Allfg, Outfl, Lsttyp, Asscfg, Amsfil, Ilin, &
      & Retcod)
   IMPLICIT NONE

   !  + + + PURPOSE + + +
   !     Dummy stub in WDIMEX for the routine that:
   !     routine to either export table dataset data
   !     (called from PRWMXE) or to list data (called from PRWMXL)
   !     to terminal or file

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER :: Messfl
   INTEGER :: Wdmsfl
   INTEGER :: Dsn
   CHARACTER(1), DIMENSION(16) :: Ltbnam
   INTEGER :: Ltbind
   INTEGER :: Allfg
   INTEGER :: Outfl
   INTEGER :: Lsttyp
   INTEGER :: Asscfg
   INTEGER :: Amsfil
   INTEGER :: Ilin
   INTEGER :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - Fortran unit number for message file
   !     WDMSFL - Fortran unit number for WDM file
   !     DSN    - dataset number on WDM file
   !     LTBNAM - table name to be used
   !     LTBIND - table index to be used
   !     ALLFG  - table names selected indicator flag
   !              0 - listing 1 table
   !              1 - listing all tables
   !     OUTFL  - Fortran unit number to output data to
   !     LSTTYP - indicates listing characteristics
   !              -2 - exporting all datasets
   !              -1 - export one dataset
   !               0 - listing to file
   !               1 - listing to screen
   !     ASSCFG - flag indicating all data (0) or associated only (1)
   !     AMSFIL - auxilary message file for table data
   !     ILIN   - count of number of lines printed
   !     RETCOD - return code

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   WRITE(*, *)
   WRITE(*, *) " ERROR, subroutine PRWMXO has been called,"
   WRITE(*, *) "        but is not included in the program."
   WRITE(*, *) "        This is probably a fatal error!"
END SUBROUTINE prwmxo
