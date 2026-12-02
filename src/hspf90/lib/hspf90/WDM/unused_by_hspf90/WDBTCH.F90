! SUBROUTINE wddsrn was moved from '../WDBTCH.F90'
SUBROUTINE wddsrn(Wdmsfl, Odsn, Ndsn, Retcod)
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  routine to renumber data sets with no user interaction

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Odsn
   INTEGER, INTENT(IN) :: Ndsn
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number for WDM file
   !  ODSN   - old data-set number
   !  NDSN   - new data-set number
   !  RETCOD - return code
   !  0 - renumber successfully completed
   !  -72 - old data set does not exist
   !  -73 - new data set already exists

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dstype, i, nrec, nxdsn, orec, prdsn, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdfdup, wdrcup

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !  does old data set exist?
   CALL wddsck(Wdmsfl, Odsn, orec, Retcod)
   IF (Retcod == 0) THEN
      !     old exists, does new data set exist?
      CALL wddsck(Wdmsfl, Ndsn, nrec, Retcod)
      IF (Retcod == 0) THEN
         !        it does, can't renumber
         Retcod = -73
      ELSE
         !        it does not, reset return code
         Retcod = 0
      END IF
   ELSE
      !     no old data set
      Retcod = -72
   END IF
   IF (Retcod == 0) THEN
      !     old data set exists, new data set does not
      rind = wdrcgo(Wdmsfl, orec)
      i = 5
      WIbuff(i, rind) = Ndsn
      CALL wdrcup(Wdmsfl, rind)
      i = 6
      dstype = WIbuff(i, rind)
      i = 1
      prdsn = WIbuff(i, rind)
      i = 2
      nxdsn = WIbuff(i, rind)
      !     update directory records, delete old entry
      i = 0
      CALL wdfdup(Wdmsfl, Odsn, i)
      !     add new entry
      CALL wdfdup(Wdmsfl, Ndsn, orec)
      !     update data set chain
      IF (nxdsn > 0) THEN
         !        update next data set's back pointer
         CALL wddsck(Wdmsfl, nxdsn, rrec, Retcod)
         rind = wdrcgo(Wdmsfl, rrec)
         WIbuff(1, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      END IF
      IF (prdsn > 0) THEN
         !        update previous data-set next pointer
         CALL wddsck(Wdmsfl, prdsn, rrec, Retcod)
         rind = wdrcgo(Wdmsfl, rrec)
         i = 2
         WIbuff(i, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      ELSE
         !        update file label record chain DSN
         rrec = 1
         rind = wdrcgo(Wdmsfl, rrec)
         i = PTsnum + (dstype - 1) * 2 + 1
         WIbuff(i, rind) = Ndsn
         CALL wdrcup(Wdmsfl, rind)
      END IF
   END IF

END SUBROUTINE wddsrn
