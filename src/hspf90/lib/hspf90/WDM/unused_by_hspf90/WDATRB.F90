! SUBROUTINE wdbsad was moved from '../WDATRB.F90'
SUBROUTINE wdbsad(Wdmsfl, Dsn, Saind, Saupfg, Sarqwd, Salen, Retcod)
   USE hspf_shared_buffer_state, ONLY: &
         wibuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  deletes search attribute on given dsn

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Dsn
   INTEGER, INTENT(IN) :: Saind
   INTEGER, INTENT(OUT) :: Saupfg
   INTEGER, INTENT(OUT) :: Sarqwd
   INTEGER, INTENT(IN) :: Salen
   INTEGER, INTENT(INOUT) :: Retcod

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - watershed data management file unit number
   !  DSN    - data-set number being modified
   !  SAIND  - index number of attribute
   !  SAUPFG - update allowed if data present flag(0-yes)
   !  SARQWD - search attribute required word
   !  SALEN  - length of attribute
   !  RETCOD - flag indicating if deletion successful
   !  0 - deletion successful
   !  -81 - data set does not exist
   !  -104 - data present, can't delete attribute
   !  -106 - attribute required for this type data set, can't delete
   !  -107 - attribute not present on this data set

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delfg, i, j, k, ldsn, lwdmfl, pdat, psa, psaval, rind, rrec, sacnt

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddpar, wddsck, wdrcup, wdsafl, wid2ud

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   delfg = 1
   Retcod = 0
   !  adjust wdm and dsn as needed
   CALL wid2ud(Wdmsfl, Dsn, lwdmfl, ldsn)
   !  does specified data set exist
   CALL wddsck(lwdmfl, ldsn, rrec, Retcod)
   IF (Retcod == 0) THEN
      !     get info about data set
      rind = wdrcgo(lwdmfl, rrec)
      !     is it ok to delete the attribute?
      CALL wddpar(rrec, Sarqwd, Saupfg, WIbuff(1, rind), delfg, Retcod)
   END IF
   IF (Retcod == 0) THEN
      !     get where attribute starts
      CALL wdsafl(Saind, WIbuff(1, rind), psaval, Retcod)
      IF (psaval > 0) THEN
         !        attribue exists and ok to delete, do it
         psa = WIbuff(10, rind)
         sacnt = WIbuff(psa, rind)
         pdat = WIbuff(11, rind)
         i = 0
         Loop_1_1: DO
            i = i + 1
            j = psa + i * 2
            IF (WIbuff(j, rind) == Saind) THEN

               IF (i < sacnt) THEN
                  !                 fix pointers for later attributes
                  DO k = i, sacnt - 1
                     j = psa + k * 2
                     WIbuff(j, rind) = WIbuff(j + 2, rind)
                     WIbuff(j + 1, rind) = WIbuff(j + 3, rind) - Salen
                  END DO
                  !                 reuse attribute data space by compacting
                  DO k = psaval, pdat - Salen - 1
                     WIbuff(k, rind) = WIbuff(k + Salen, rind)
                  END DO
               END IF
               !              remove last attribute pointers
               j = psa + sacnt * 2
               WIbuff(j, rind) = 0
               WIbuff(j + 1, rind) = 0
               !              remove last attribute data
               DO k = pdat - Salen, pdat - 1
                  WIbuff(k, rind) = -999
               END DO
               !              reduce attribute counter
               sacnt = sacnt - 1
               WIbuff(psa, rind) = sacnt
               !              save revised label
               CALL wdrcup(lwdmfl, rind)
               EXIT Loop_1_1
            END IF
         END DO Loop_1_1
      END IF
   END IF

END SUBROUTINE wdbsad

! SUBROUTINE wdfnds was moved from '../WDATRB.F90'
SUBROUTINE wdfnds(Wdmsfl, Type, Sacnt, Saind, Satyp, Sabeg, Saval, Salen, Saimin, Saimax, Sarmin, &
      & Sarmax, Sacond, Saor, Maxdsn, Dsnmin, Dsnmax, Dsn, Dsncnt, Dsbful)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   USE hspf_wdm_file_location_state, ONLY: &
         ptsnum
   USE hspf_shared_buffer_state, ONLY: &
         wibuff, &
         wrbuff
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  search WDM file for datasets matching search criteria
   !  This is a non-interactive version of PRWFDS.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Wdmsfl
   INTEGER, INTENT(IN) :: Type
   INTEGER, INTENT(IN) :: Sacnt
   INTEGER, DIMENSION(*), INTENT(IN) :: Saind
   INTEGER, DIMENSION(*), INTENT(IN) :: Satyp
   INTEGER, DIMENSION(*), INTENT(IN) :: Sabeg
   INTEGER(KIND=INT32), DIMENSION(30), INTENT(IN) :: Saval
   INTEGER, DIMENSION(*), INTENT(IN) :: Salen
   INTEGER, DIMENSION(*), INTENT(IN) :: Saimin
   INTEGER, DIMENSION(*), INTENT(IN) :: Saimax
   REAL, DIMENSION(*), INTENT(IN) :: Sarmin
   REAL, DIMENSION(*), INTENT(IN) :: Sarmax
   INTEGER, DIMENSION(*), INTENT(IN) :: Sacond
   INTEGER, DIMENSION(*), INTENT(IN) :: Saor
   INTEGER, INTENT(IN) :: Maxdsn
   INTEGER, INTENT(IN) :: Dsnmin
   INTEGER, INTENT(IN) :: Dsnmax
   INTEGER, INTENT(INOUT), DIMENSION(Maxdsn) :: Dsn
   INTEGER, INTENT(INOUT) :: Dsncnt
   INTEGER, INTENT(OUT) :: Dsbful

   !  + + + ARGUMENT DEFINITIONS + + +
   !  WDMSFL - Fortran unit number of WDM file
   !  TYPE   - type of dataset searching for, 1- timeseries
   !  SACNT  - number of search attributes to be considered
   !  SAIND  - array of search attribute index numbers
   !  SATYP  - array of search attribute type indicators
   !  1 - integer number
   !  2 - real number
   !  3 - alphanumeric character
   !  SABEG  - array of beginning positions in value arrays
   !  SAVAL  - array of character values
   !  SALEN  - array of search attribute lengths
   !  SAIMIN - array of minimum acceptable values, integer attributes
   !  SAIMAX - array of maximum acceptable values, integer attributes
   !  SARMIN - array of minimum acceptable values, real attributes
   !  SARMAX - array of maximum acceptable values, real attributes
   !  SACOND - array of condition values,
   !  1 - true
   !  2 - false
   !  SAOR   - array of or condition values
   !  MAXDSN - maximum number of dataset numbers allowed
   !  DSNMIN - minimum dataset number to consider
   !  DSNMAX - maxiumu dataset number to consider
   !  DSN    - array of dataset numbers
   !  DSNCNT - count of dataset numbers found
   !  DSBFUL - indicator flag for full DSN array
   !  0 - no
   !  1 - yes

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: dsntmp, i, j, ndsn, noadd, nochk, nomat, nosa, odsnct, pfdsn, retc, rind, rrec

   !  + + + FUNCTIONS + + +
   INTEGER, EXTERNAL :: wdrcgo

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL wddsck, wdfnck

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   odsnct = Dsncnt
   nosa = 0
   nomat = 0
   nochk = 0
   noadd = 0
   IF (Type >= 0) THEN
      i = 0
      !     loop looking by type
      50 i = i + 1
      IF (i == Type .OR. Type == 0) THEN
         !        bring file definition record into memory
         rrec = 1
         rind = wdrcgo(Wdmsfl, rrec)
         !        calculate pointers within file definition record
         pfdsn = PTsnum + (i - 1) * 2 + 1
         dsntmp = WIbuff(pfdsn, rind)

         IF (dsntmp > 0) THEN
            Loop_1_1: DO
               !              loop to check datasets
               CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
               rind = wdrcgo(Wdmsfl, rrec)
               ndsn = WIbuff(2, rind)
               CALL wdfnck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, &
                     & Saval, Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Maxdsn, &
                     & nosa, nomat, nochk, noadd, Dsn, Dsncnt, Dsbful)
               dsntmp = ndsn
               IF (Dsbful/=0 .OR. dsntmp <= 0) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      END IF
      IF (Dsbful == 0 .AND. i < 9) GOTO 50
   ELSE IF (Type == -1) THEN
      !     loop looking by dsn range
      dsntmp = Dsnmin
      Loop_1_2: DO
         CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
         IF (retc == 0) THEN
            rind = wdrcgo(Wdmsfl, rrec)
            CALL wdfnck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, Saval&
                  , &
                  & Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Maxdsn, nosa, nomat, &
                  & nochk, noadd, Dsn, Dsncnt, Dsbful)
         END IF
         dsntmp = dsntmp + 1
         IF (dsntmp > Dsnmax .OR. Dsbful/=0) EXIT Loop_1_2
      END DO Loop_1_2
   ELSE
      !     loop looking for buffer subset
      i = 1
      Loop_1_4: DO
         dsntmp = Dsn(i)
         CALL wddsck(Wdmsfl, dsntmp, rrec, retc)
         rind = wdrcgo(Wdmsfl, rrec)
         CALL wdfnck(dsntmp, WIbuff(1, rind), WRbuff(1, rind), Sacnt, Saind, Satyp, Sabeg, Saval, &
               & Salen, Saimin, Saimax, Sarmin, Sarmax, Sacond, Saor, Maxdsn, nosa, nomat, &
               & nochk, noadd, Dsn, Dsncnt, Dsbful)
         IF (noadd > 0) THEN
            !           dataset met the search criteria
            i = i + 1
            noadd = 0
         ELSE
            !           not a match, dataset in buffer, remove it
            j = i
            IF (j < Dsncnt) THEN
               Loop_2_3: DO
                  Dsn(j) = Dsn(j + 1)
                  j = j + 1
                  IF (j >= Dsncnt) EXIT Loop_2_3
               END DO Loop_2_3
            END IF
            Dsn(Dsncnt) = 0
            Dsncnt = Dsncnt - 1
         END IF
         IF (i > Dsncnt) EXIT Loop_1_4
      END DO Loop_1_4
   END IF

END SUBROUTINE wdfnds

! SUBROUTINE wdvrsn was moved from '../WDATRB.F90'
SUBROUTINE wdvrsn
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !  Dummy routine to include unix what version information for the
   !  wdm library.

   !  + + + DUMMY ARGUMENTS + + +

   !  + + + ARGUMENT DEFINITIONS + + +

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(LEN=64) :: versn

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +
   INCLUDE 'FVERSN.INC'

   !  + + + END SPECIFICATIONS + + +

END SUBROUTINE wdvrsn
