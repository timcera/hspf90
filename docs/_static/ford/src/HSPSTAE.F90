SUBROUTINE hspf_ini(Delt, Opst, Opnd, Opntab, Exupfg, Extwid)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Passes start-up information from HSPF to integrated model driver
   !     program, and returns the number of intervals to run.  If a run
   !     has multiple INSPANs, the driver must be able to respond to
   !     multiple messages from this subroutine, each with its own DELT.

   !     dummy for the DOS version of HSPF

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Delt
   INTEGER, INTENT(IN) :: Opst
   INTEGER, INTENT(IN) :: Opnd
   INTEGER, INTENT(IN), DIMENSION(20, Opnd) :: Opntab
   INTEGER, INTENT(OUT) :: Exupfg
   INTEGER, INTENT(OUT) :: Extwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT   - timestep of run, in minutes
   !     OPST   - first operation of this ingroup
   !     OPND   - last operation of this ingroup
   !     OPNTAB - table of operation information and keys
   !     EXUPFG - flag indicating whether updates are needed from
   !              external driver during the run
   !     EXTWID - maximum inspan width required by external driver

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Exupfg = 0
   Extwid = 0

END SUBROUTINE hspf_ini


SUBROUTINE ext_update(Wdmsfl, Fopkey, Lopkey, Osupm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Pause the run each inspan, read updates from file, and alter OSV as
   !     needed.

   !     dummy for the DOS version of HSPF

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Wdmsfl
   INTEGER, INTENT(IN) :: Fopkey
   INTEGER, INTENT(IN) :: Lopkey
   INTEGER, INTENT(IN), DIMENSION(11, Lopkey) :: Osupm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     WDMSFL - array of WDM file unit numbers
   !     FOPKEY - pointer to first operation in osuper file
   !     LOPKEY - pointer to last operation in osuper file
   !     OSUPM  - osuper file

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE ext_update
