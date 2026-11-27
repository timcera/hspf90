SUBROUTINE firstp(Outlev, Uunits, Delt60, Gnum, Gsub, Gnvals, Num, Subbas, Nvals, Cnum, Bnum, &
      & Lsno, Messu, Msgfl, Wcount, Gparm, Sparm, Uparm, Lparm, Aparm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process reaction parameters required for first-order kinetics

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Gnum
   INTEGER, INTENT(IN) :: Gsub
   INTEGER, INTENT(IN) :: Gnvals
   INTEGER, INTENT(IN) :: Num
   INTEGER, INTENT(IN) :: Subbas
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Bnum
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Wcount
   REAL, INTENT(IN), DIMENSION(Gnvals) :: Gparm
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Sparm
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Uparm
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Lparm
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Aparm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interpreter output level
   !     UUNITS - system of units   1-english, 2-metric
   !     DELT60 - simulation time interval in hours
   !     GNUM   - ???
   !     GSUB   - ???
   !     GNVALS - ???
   !     NUM    - ???
   !     SUBBAS - ???
   !     NVALS  - ???
   !     CNUM   - ???
   !     BNUM   - ???
   !     LSNO   - land surface id number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of warning message file
   !     WCOUNT - ???
   !     GPARM  - ???
   !     SPARM  - ???
   !     UPARM  - ???
   !     LPARM  - ???
   !     APARM  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(4), DIMENSION(4), SAVE :: layid

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sub

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA layid/"SURF", "UPPR", "LOWR", "GRND"/

   !  + + + EXTERNALS + + +
   EXTERNAL fsttab, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Outlev > 2) THEN
      !       processing kinetic parameters message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PARAMETERS TO BE USED FOR FIRST-ORDER KINETIC ", "REACTIONS")
   END IF

   !     get general parameters, such as first-order kinetics temp
   !     correction factors
   CALL rtable(Gnum, Gsub, Gnvals, Uunits, Gparm)

   IF (Outlev > 2) THEN
      !       surface layer message
      WRITE(Messu, 99002)
      99002 FORMAT(/, " PARAMETERS FOR SURFACE LAYER")
   END IF
   sub = Subbas + 1
   CALL fsttab(Num, sub, Nvals, Uunits, Delt60, Cnum, Bnum, Lsno, Messu, Msgfl, layid(1), Wcount, &
         & Sparm)

   IF (Outlev > 2) THEN
      !       upper layer message
      WRITE(Messu, 99003)
      99003 FORMAT(/, " PARAMETERS FOR UPPER LAYER")
   END IF
   sub = Subbas + 2
   CALL fsttab(Num, sub, Nvals, Uunits, Delt60, Cnum, Bnum, Lsno, Messu, Msgfl, layid(2), Wcount, &
         & Uparm)

   IF (Outlev > 2) THEN
      !       lower layer message
      WRITE(Messu, 99004)
      99004 FORMAT(/, " PARAMETERS FOR LOWER LAYER")
   END IF
   sub = Subbas + 3
   CALL fsttab(Num, sub, Nvals, Uunits, Delt60, Cnum, Bnum, Lsno, Messu, Msgfl, layid(3), Wcount, &
         & Lparm)

   IF (Outlev > 2) THEN
      !       active groundwater layer message
      WRITE(Messu, 99005)
      99005 FORMAT(/, " PARAMETERS FOR ACTIVE GROUNDWATER LAYER")
   END IF
   sub = Subbas + 4
   CALL fsttab(Num, sub, Nvals, Uunits, Delt60, Cnum, Bnum, Lsno, Messu, Msgfl, layid(4), Wcount, &
         & Aparm)

END SUBROUTINE firstp


SUBROUTINE fsttab(Tnum, Tsub, Nvals, Uunits, Delt60, Cnum, Bnum, Lsno, Messu, Msgfl, Layid, &
      & Wcount, Rval)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a table containing first-order reaction parameters

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tnum
   INTEGER, INTENT(IN) :: Tsub
   INTEGER, INTENT(IN) :: Nvals
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Cnum
   INTEGER, INTENT(IN) :: Bnum
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   CHARACTER(4), INTENT(IN) :: Layid
   INTEGER, INTENT(INOUT) :: Wcount
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Rval

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TNUM   - ???
   !     TSUB   - ???
   !     NVALS  - ???
   !     UUNITS - system of units   1-english, 2-metric
   !     DELT60 - simulation time interval in hours
   !     CNUM   - ???
   !     BNUM   - ???
   !     LSNO   - land surface id number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of hspf message file
   !     LAYID  - ???
   !     WCOUNT - ???
   !     RVAL   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   INTEGER :: i, i4, sclu, sgrp, warnfg
   INTEGER, DIMENSION(10) :: warng

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omsti, rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     error/warn message cluster
   sclu = 308

   CALL rtable(Tnum, Tsub, Nvals, Uunits, Rval)

   !     change units from 1/day to 1/ivl
   DO i = 1, Nvals
      Rval(i) = Rval(i) * Delt60 / 24.0
   END DO

   !     check whether they are likely to give negative concentrations
   !     adsorption/desorption rate parms
   warnfg = 0
   DO i = 1, 2
      i4 = Cnum
      IF ((Rval(i) * float(i4)) > 0.5) THEN
         !         likely problem
         warnfg = 1
         warng(i) = 1
      ELSE
         warng(i) = 0
      END IF
   END DO

   IF (Nvals > 2) THEN
      !       biochemical rate parms
      DO i = 3, Nvals
         i4 = Bnum
         IF ((Rval(i) * float(i4)) > 0.5) THEN
            warnfg = 1
            warng(i) = 1
         ELSE
            warng(i) = 0
         END IF
      END DO
   END IF

   IF (warnfg == 1) THEN
      !       one or more rate parms is likely to give negative concs
      CALL omsti(Lsno)
      DO i = 1, Nvals
         CALL omsti(warng(i))
      END DO
      chstr = Layid
      i4 = 4
      CALL omstc(i4, chstr1)
      sgrp = 4
      CALL omsg(Messu, Msgfl, sclu, sgrp, Wcount)
   END IF

END SUBROUTINE fsttab


SUBROUTINE plntpm(Messu, Vutfg, Num1, Uunits, Delt60, Outlev, Num2, Kpl, Skplm, Ukplm, Lkplm, &
      & Akplm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process plant uptake parameters

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Vutfg
   INTEGER, INTENT(IN) :: Num1
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Num2
   REAL, INTENT(INOUT), DIMENSION(4) :: Kpl
   REAL, INTENT(INOUT), DIMENSION(12) :: Skplm
   REAL, INTENT(INOUT), DIMENSION(12) :: Ukplm
   REAL, INTENT(INOUT), DIMENSION(12) :: Lkplm
   REAL, INTENT(INOUT), DIMENSION(12) :: Akplm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     VUTFG  - ???
   !     NUM1   - ???
   !     UUNITS - system of units   1-english, 2-metric
   !     DELT60 - simulation time interval in hours
   !     OUTLEV - run interpreter output level
   !     NUM2   - ???
   !     KPL    - ???
   !     SKPLM  - ???
   !     UKPLM  - ???
   !     LKPLM  - ???
   !     AKPLM  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, i1, i12, i2, i3, i4, j

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1
   i2 = 2
   i3 = 3
   i4 = 4
   i12 = 12
   IF (Vutfg == 0) THEN
      !       plant uptake reaction rate parms do not vary throughout year
      CALL rtable(Num1, i1, i4, Uunits, Kpl)

      !       convert units to 1/ivl
      DO j = 1, 4
         Kpl(j) = Kpl(j) * Delt60 / 24.0
      END DO
   ELSE
      !       parms do vary throughout the year
      IF (Outlev > 2) THEN
         !         header message
         WRITE(Messu, 99001)

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, " PLANT UPTAKE RATE PARAMETERS FOR SURFACE, ", &
               &"UPPER, LOWER, AND GROUNDWATER LAYERS (1/DAY)")
      END IF

      CALL rtable(Num2, i1, i12, Uunits, Skplm)

      CALL rtable(Num2, i2, i12, Uunits, Ukplm)

      CALL rtable(Num2, i3, i12, Uunits, Lkplm)

      CALL rtable(Num2, i4, i12, Uunits, Akplm)

      !       convert units from 1/day to 1/ivl
      DO i = 1, 12
         Skplm(i) = Skplm(i) * Delt60 / 24.0
         Ukplm(i) = Ukplm(i) * Delt60 / 24.0
         Lkplm(i) = Lkplm(i) * Delt60 / 24.0
         Akplm(i) = Akplm(i) * Delt60 / 24.0
      END DO
   END IF

END SUBROUTINE plntpm


SUBROUTINE svalp(Outlev, Messu, Uunits, Gnum, Gsub, Num, Subbas, Gparm, Sparm, Uparm, Lparm, &
      & Aparm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process parameters required for single-valued freundlich
   !     adsorption/desorption calculations

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Gnum
   INTEGER, INTENT(IN) :: Gsub
   INTEGER, INTENT(IN) :: Num
   INTEGER, INTENT(IN) :: Subbas
   REAL, INTENT(INOUT), DIMENSION(1) :: Gparm
   REAL, INTENT(INOUT), DIMENSION(4) :: Sparm
   REAL, INTENT(INOUT), DIMENSION(4) :: Uparm
   REAL, INTENT(INOUT), DIMENSION(4) :: Lparm
   REAL, INTENT(INOUT), DIMENSION(4) :: Aparm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OUTLEV - run interpreter output level
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     UUNITS - system of units   1-english, 2-metric
   !     GNUM   - ???
   !     GSUB   - ???
   !     NUM    - ???
   !     SUBBAS - ???
   !     GPARM  - ???
   !     SPARM  - ???
   !     UPARM  - ???
   !     LPARM  - ???
   !     APARM  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: cmax
   INTEGER :: i1, sub

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable, svtab

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i1 = 1

   IF (Outlev > 2) THEN
      !       parameters message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PARAMETERS TO BE USED FOR SINGLE-VALUED ", &
            &"FREUNDLICH ADSORPTION/DESORPTION CALCULATIONS")
   END IF

   !     get cmax - maximum solubility
   CALL rtable(Gnum, Gsub, i1, Uunits, Gparm)
   cmax = Gparm(1)

   IF (Outlev > 2) THEN
      !       surface layer message
      WRITE(Messu, 99002)
      99002 FORMAT(/, " PARAMETERS FOR SURFACE LAYER")
   END IF
   sub = Subbas + 1
   CALL svtab(Num, sub, Uunits, cmax, Sparm)

   IF (Outlev > 2) THEN
      !       upper layer message
      WRITE(Messu, 99003)
      99003 FORMAT(/, " PARAMETERS FOR THE UPPER LAYER")
   END IF
   sub = Subbas + 2
   CALL svtab(Num, sub, Uunits, cmax, Uparm)

   IF (Outlev > 2) THEN
      !       lower layer message
      WRITE(Messu, 99004)
      99004 FORMAT(/, " PARAMETERS FOR THE LOWER LAYER")
   END IF
   sub = Subbas + 3
   CALL svtab(Num, sub, Uunits, cmax, Lparm)

   IF (Outlev > 2) THEN
      !       groundwater layer message
      WRITE(Messu, 99005)
      99005 FORMAT(/, " PARAMETERS FOR THE ACTIVE GROUNDWATER LAYER")
   END IF
   sub = Subbas + 4
   CALL svtab(Num, sub, Uunits, cmax, Aparm)

END SUBROUTINE svalp


SUBROUTINE svtab(Tnum, Tsub, Uunits, Cmax, Parm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process a table containing single-valued freundlich reaction
   !     parameters

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Tnum
   INTEGER, INTENT(IN) :: Tsub
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(IN) :: Cmax
   REAL, INTENT(INOUT), DIMENSION(4) :: Parm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TNUM   - table id number
   !     TSUB   - table subscript
   !     UUNITS - system of units   1-english, 2-metric
   !     CMAX   - ???
   !     PARM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i3
   REAL, DIMENSION(3) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   i3 = 3
   CALL rtable(Tnum, Tsub, i3, Uunits, rval)

   !     fixed capacity - xfix
   Parm(1) = rval(1)

   !     freundlich k
   Parm(3) = rval(2)

   !     freundlich n - store its inverse
   Parm(4) = 1.0 / rval(3)

   !     calculate xmax - max adsorption capacity
   Parm(2) = Parm(3) * (Cmax**Parm(4)) + Parm(1)

END SUBROUTINE svtab


SUBROUTINE soldat(Uunits, Soilm, Soild)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get data on properties of soil - table-type soil-data

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(INOUT), DIMENSION(5) :: Soilm
   REAL, INTENT(INOUT), DIMENSION(4) :: Soild

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UUNITS - system of units   1-english, 2-metric
   !     SOILM  - mass of soil in layer
   !     SOILD  - depth of soil layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: fact
   INTEGER :: i, nval, tbno, tbsb
   REAL, DIMENSION(8) :: rval

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tbno = 27
   tbsb = 1
   nval = 8
   CALL rtable(tbno, tbsb, nval, Uunits, rval)

   !     convert soil depths to mass
   IF (Uunits == 1) THEN
      !       ft3/acre-inch
      fact = 3.63E03
   ELSE
      !       kg.cm2/g.ha
      fact = 1.00E05
   END IF

   DO i = 1, 4
      Soild(i) = rval(i)
      Soilm(i + 1) = Soild(i) * rval(i + 4) * fact
   END DO

   !     get mass of surface layer in tons/acre
   IF (Uunits == 1) THEN
      Soilm(1) = Soilm(2) / 2000.0
   ELSE
      Soilm(1) = Soilm(2) / 2241.0
   END IF

END SUBROUTINE soldat


SUBROUTINE storge(Messu, Outlev, Uunits, Num, Nvals, Headg, Numi, Nvalsi, Sub, Subi, Smat, Umat, &
      & Imat, Lmat, Amat, Tmat, Totmat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Process input of the initial storages of a material in the soil

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Num
   INTEGER, INTENT(IN) :: Nvals
   CHARACTER(60), INTENT(IN) :: Headg
   INTEGER, INTENT(IN) :: Numi
   INTEGER, INTENT(IN) :: Nvalsi
   INTEGER, INTENT(INOUT) :: Sub
   INTEGER, INTENT(INOUT) :: Subi
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Smat
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Umat
   REAL, INTENT(INOUT), DIMENSION(Nvalsi) :: Imat
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Lmat
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Amat
   REAL, INTENT(INOUT), DIMENSION(Nvals) :: Tmat
   REAL, INTENT(INOUT) :: Totmat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     OUTLEV - run interpreter output level
   !     UUNITS - system of units   1-english, 2-metric
   !     NUM    - ???
   !     NVALS  - ???
   !     HEADG  - ???
   !     NUMI   - ???
   !     NVALSI - ???
   !     SUB    - ???
   !     SUBI   - ???
   !     SMAT   - ???
   !     UMAT   - ???
   !     IMAT   - ???
   !     LMAT   - ???
   !     AMAT   - ???
   !     TMAT   - ???
   !     TOTMAT - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(8), DIMENSION(2), SAVE :: agunit

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA agunit/"(LB/AC) ", "(KG/HA) "/
   99002 FORMAT(/, " SEGMENT-WIDE STORAGES IN SURFACE, UPPER, AND ", "INTERFLOW LAYERS ", 3X, a8)

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     topsoil layers have not been subdivided into blocks
   IF (Outlev > 2) THEN
      !       processing total storage message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " SEGMENT-WIDE STORAGES IN SURFACE, UPPER, AND ", "INTERFLOW LAYERS")
   END IF
   Sub = Sub + 1
   CALL rtable(Num, Sub, Nvals, Uunits, Smat)

   Sub = Sub + 1
   CALL rtable(Num, Sub, Nvals, Uunits, Umat)

   Subi = Subi + 1
   CALL rtable(Numi, Subi, Nvalsi, Uunits, Imat)

   IF (Outlev > 2) THEN
      !       storage summary message
      WRITE(Messu, 99005)
      99005 FORMAT(/, " SEGMENT-WIDE STORAGES IN LOWER AND ACTIVE ", "GROUNDWATER LAYERS")
   END IF
   Sub = Sub + 1
   CALL rtable(Num, Sub, Nvals, Uunits, Lmat)

   Sub = Sub + 1
   CALL rtable(Num, Sub, Nvals, Uunits, Amat)

   !     determine total storage in the system
   DO i = 1, Nvals
      Tmat(i) = Smat(i) + Umat(i) + Lmat(i) + Amat(i)
   END DO

   !     add in materials in interflow storage
   DO i = 1, Nvalsi
      IF ((i == 1) .OR. (i == 2)) THEN
         !         normal interflow storages
         Tmat(2 + i) = Imat(i) + Tmat(2 + i)
      ELSE IF (i == 3) THEN
         !         labile organic nitrogen
         Tmat(1) = Imat(i) + Tmat(1)
      ELSE IF (i == 4) THEN
         !         labile organic nitrogen
         Tmat(6) = Imat(i) + Tmat(6)
      ELSE IF ((i == 5) .OR. (i == 6)) THEN
         !         above-ground plant n or litter n
         Tmat(5) = Imat(i) + Tmat(5)
      END IF
   END DO

   !     grand total
   Totmat = 0.0
   DO i = 1, Nvals
      Totmat = Totmat + Tmat(i)
   END DO

   IF (Outlev > 2) THEN
      !       total message
      WRITE(Messu, 99006) agunit(Uunits)
      99006 FORMAT(/, " TOTAL STORAGE IN THE SEGMENT ", 3X, a8)
      WRITE(Messu, 99003) Headg
      99003 FORMAT(/, " ", a60)
      WRITE(Messu, 99004) Tmat
      99004 FORMAT(" ", 10(1PE10.3))
      WRITE(Messu, 99007) Totmat
      99007 FORMAT(/, " GRAND TOTAL IS: ", 1PE10.3)
   END IF

END SUBROUTINE storge


SUBROUTINE topmov(Frac, Sscm, Uscm, Iscm, Tscm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Move solutes with the water in the topsoil (surface and
   !     upper layers) and update storages

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN), DIMENSION(5) :: Frac
   REAL, INTENT(INOUT) :: Sscm
   REAL, INTENT(INOUT) :: Uscm
   REAL, INTENT(INOUT) :: Iscm
   REAL, INTENT(OUT), DIMENSION(5) :: Tscm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FRAC   - ???
   !     SSCM   - ???
   !     USCM   - ???
   !     ISCM   - ???
   !     TSCM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dummy, fii, fio, fso, fsp, fup, iicm, iocm, socm, spcm, upcm

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     units of fluxes are mass/area-ivl and storages are mass/area,
   !     i.e. lbs/acre for english units and kg/ha for metric units

   !     assign fractional fluxes to local variables
   fso = Frac(1)
   fsp = Frac(2)
   fii = Frac(3)
   fup = Frac(4)
   fio = Frac(5)

   !     surface layer
   dummy = fso + fsp
   IF (Sscm > 1.0E-8 .AND. dummy > 0.0) THEN
      !       there is sufficient solute in surface layer storage that is to
      !       be moved by water determine the amount in surface (runoff) outflow
      socm = Sscm * fso

      !       determine the amount (leached) percolated from the
      !       surface layer storage to upper layer storage
      spcm = Sscm * fsp

      !       remove from the surface layer storage
      Sscm = Sscm - (socm + spcm)
      !         adjust, in case round-off has made storage negative
      IF (Sscm < 1.0E-10) Sscm = 1.0E-10
   ELSE
      !       there is either very little solute in the surface layer
      !       storage, or there is no water moving from that layer that
      !       will transport solute
      socm = 0.0
      spcm = 0.0
   END IF

   !     upper layer
   !     add solute leached from the surface layer to the upper layer storage
   Uscm = Uscm + spcm

   dummy = Uscm + Iscm
   IF (dummy > 1.0E-7) THEN
      !       there is some solute in the upper layer storages (principal
      !       and interflow)
      !       determine the amount (leached) percolated from the
      !       upper layer storage to lower layer storage
      upcm = Uscm * fup

      !       determine transfer from the upper layer principal storage
      !       to the upper layer transitory (interflow) storage
      iicm = Uscm * fii

      !       add to interflow storage
      Iscm = Iscm + iicm

      !       determine amount carried in interflow outflow
      iocm = Iscm * fio

      !       remove from interflow storage
      Iscm = Iscm - iocm
      !         adjust, in case round-off has made storage negative
      IF (Iscm < 0.0) Iscm = 0.0

      !       remove solutes from the upper layer principal storage
      Uscm = Uscm - (iicm + upcm)
      !         adjust, in case round-off has made storage negative
      IF (Uscm < 0.0) Uscm = 0.0
   ELSE
      !       there is very little solute in the upper layer (principal
      !       and interflow) storages so zero fluxes
      upcm = 0.0
      iicm = 0.0
      iocm = 0.0
   END IF

   !     assign chemical fluxes to "permanent" storage
   Tscm(1) = socm
   Tscm(2) = spcm
   Tscm(3) = upcm
   Tscm(4) = iicm
   Tscm(5) = iocm

END SUBROUTINE topmov


SUBROUTINE agrget(Messu, Msgfl, Datim, Lsno, Sedfg, Mstlfg, Pstfg, Tmpfg, Ivl1, Sosdfp, Mstfp, &
      & Fracfp, Sltfp, Ultfp, Lgtfp, Secnam, Sosed, Mst, Frac, Sltmp, Ultmp, Lgtmp)
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get time series required by agri-chemical sections

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Sedfg
   INTEGER, INTENT(IN) :: Mstlfg
   INTEGER, INTENT(IN) :: Pstfg
   INTEGER, INTENT(IN) :: Tmpfg
   INTEGER, INTENT(IN) :: Ivl1
   INTEGER, INTENT(IN) :: Sosdfp
   INTEGER, INTENT(IN), DIMENSION(5) :: Mstfp
   INTEGER, INTENT(IN), DIMENSION(8) :: Fracfp
   INTEGER, INTENT(IN) :: Sltfp
   INTEGER, INTENT(IN) :: Ultfp
   INTEGER, INTENT(IN) :: Lgtfp
   CHARACTER(6), INTENT(IN) :: Secnam
   REAL, INTENT(OUT) :: Sosed
   REAL, INTENT(OUT), DIMENSION(5) :: Mst
   REAL, INTENT(OUT), DIMENSION(8) :: Frac
   REAL, INTENT(OUT) :: Sltmp
   REAL, INTENT(OUT) :: Ultmp
   REAL, INTENT(OUT) :: Lgtmp

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ???
   !     MSGFL  - ???
   !     DATIM  - ???
   !     LSNO   - ???
   !     SEDFG  - ???
   !     MSTLFG - ???
   !     PSTFG  - ???
   !     TMPFG  - ???
   !     IVL1   - ???
   !     SOSDFP - ???
   !     MSTFP  - ???
   !     FRACFP - ???
   !     SLTFP  - ???
   !     ULTFP  - ???
   !     LGTFP  - ???
   !     SECNAM - ???
   !     SOSED  - ???
   !     MST    - ???
   !     FRAC   - ???
   !     SLTMP  - ???
   !     ULTMP  - ???
   !     LGTMP  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), SAVE :: optyp

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: flgval, j, reqfg
   CHARACTER(6) :: msecnm, opfgnm, tsnam
   INTEGER, DIMENSION(2) :: tssub

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA optyp/"PERLND"/

   !  + + + EXTERNALS + + +
   EXTERNAL hreqts

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sedfg == 0) THEN
      !       read time series supplied by sedmnt
      !       surface and upper layers of the land segment have not
      !       been subdivided into blocks
      !THJ        SOSED= PAD(SOSDFP+IVL1)
      reqfg = 3
      msecnm = "SEDMNT"
      tsnam = "SOSED "
      CALL hreqts(Sosdfp, Ivl1, reqfg, Messu, Msgfl, Datim, optyp, Lsno, tsnam, tssub, Secnam, &
            & msecnm, opfgnm, flgval, Sosed)
      !       the above time series are available from sedmnt
   END IF

   IF (Mstlfg == 0) THEN
      !       read time series supplied by mstlay
      reqfg = 3
      tsnam = "MST   "
      DO j = 1, 5
         !THJ          MST(J)= PAD(MSTFP(J)+IVL1)
         CALL hreqts(Mstfp(j), Ivl1, reqfg, Messu, Msgfl, Datim, optyp, Lsno, tsnam, tssub, &
               & Secnam, msecnm, opfgnm, flgval, Mst(j))
      END DO

      tsnam = "FRAC  "
      DO j = 1, 8
         !THJ          FRAC(J)= PAD(FRACFP(J)+IVL1)
         CALL hreqts(Fracfp(j), Ivl1, reqfg, Messu, Msgfl, Datim, optyp, Lsno, tsnam, tssub, &
               & Secnam, msecnm, opfgnm, flgval, Frac(j))
      END DO
      !       the above time series are available from mstlay
   END IF

   IF (Tmpfg == 1) THEN
      !       soil temperature is required, find it somewhere.
      IF (Pstfg == 0) THEN
         Sltmp = PAd(Sltfp + Ivl1)
         Ultmp = PAd(Ultfp + Ivl1)
         Lgtmp = PAd(Lgtfp + Ivl1)
         !         the above time series are available from pstemp
      END IF
   END IF

END SUBROUTINE agrget


SUBROUTINE iter(Tcm, Moistm, Soilm, Kf, Ni, Xfix, Itmax, Cmid, Layid, Lsno, Messu, Msgfl, Datim, &
      & Fixcap, C, Ecnt, X)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Iterate until a sufficiently close approximation for the adsorbed
   !     and solution values on the freundlich isotherm is reached

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Tcm
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   REAL, INTENT(IN) :: Kf
   REAL, INTENT(IN) :: Ni
   REAL, INTENT(IN) :: Xfix
   INTEGER, INTENT(IN) :: Itmax
   CHARACTER(4), INTENT(IN), DIMENSION(5) :: Cmid
   CHARACTER(4), INTENT(IN) :: Layid
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   REAL, INTENT(IN) :: Fixcap
   REAL, INTENT(INOUT) :: C
   INTEGER, INTENT(INOUT) :: Ecnt
   REAL, INTENT(INOUT) :: X

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TCM    - ???
   !     MOISTM - ???
   !     SOILM  - ???
   !     KF     - ???
   !     NI     - ???
   !     XFIX   - ???
   !     ITMAX  - ???
   !     CMID   - ???
   !     LAYID  - ???
   !     BLK    - current block number
   !     LSNO   - land surface id number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of error message file
   !     FIXCAP - ???
   !     C      - ???
   !     ECNT   - ???
   !     X      - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(4) :: chstr
   CHARACTER(1), DIMENSION(4) :: chstr1
   CHARACTER(1), DIMENSION(20) :: chstr2
   CHARACTER(4), DIMENSION(5) :: chstr4
   INTEGER :: count, i20, i4, j, sclu, sgrp
   REAL :: denom, frac, rclose

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(chstr, chstr1)
   EQUIVALENCE(chstr4, chstr2)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     error/warn message cluster
   sclu = 308
   i4 = 4
   i20 = 20
   count = 0
   Loop_1_1: DO

      !     dountil

      !       estimate adsorbed phase value
      X = Kf * (C**Ni) + Xfix

      !       recalculate the fraction which compares the freundlich
      !       estimates with the total chemical
      denom = (X * Soilm + C * Moistm) * 1.0E-06 - Fixcap
      IF (denom <= 0.0) THEN
         !         denominator too small - perturb to make positive
         frac = 2.0
         WRITE(Messu, *) "WARNING - ITER: DENOM", denom, " COUNT", count, " FRAC 2.0"
      ELSE
         !         denominator is ok - compute next iteration
         frac = (Tcm - Fixcap) / denom
      END IF

      !       determine if these estimates are acceptable
      rclose = frac - 1.0

      IF ((abs(rclose) > 0.01) .AND. (count <= Itmax)) THEN
         !         get ready for new iteration

         count = count + 1

         !         estimate solution phase value
         C = C * frac
      END IF
      IF ((abs(rclose) <= 0.01) .OR. (count > Itmax)) THEN

         IF (count >= Itmax) THEN
            !       iterative freundlich solution did not converge
            !       before reaching the iteration limit - error
            CALL omstd(Datim)
            CALL omsti(Lsno)
            chstr = Layid
            CALL omstc(i4, chstr1)
            DO j = 1, 5
               !         put char*4 arg into local for equivalencing
               chstr4(j) = Cmid(j)
            END DO
            CALL omstc(i20, chstr2)
            CALL omstr(frac)
            CALL omstr(Tcm)
            CALL omstr(X)
            CALL omstr(Soilm)
            CALL omstr(C)
            CALL omstr(Moistm)
            sgrp = 1
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecnt)
         END IF
         !     adjust c and x to account for tolerance in the iterative
         !     process
         C = C * frac
         X = Xfix + (X - Xfix) * frac
         EXIT Loop_1_1
      END IF
   END DO Loop_1_1

END SUBROUTINE iter


SUBROUTINE sdfrac(Sosed, Slme, Lsno, Datim, Messu, Msgfl, Wcnt1, Wcnt2, Fsd)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the fraction of the surface layer that is eroding -
   !     units are tons/acre-ivl for the amount eroded, sosed, and
   !     tons/acre for the amount of surface layer soil, slme

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Sosed
   REAL, INTENT(IN) :: Slme
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(INOUT) :: Wcnt1
   INTEGER, INTENT(INOUT) :: Wcnt2
   REAL, INTENT(INOUT) :: Fsd

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SOSED  - ???
   !     SLME   - ???
   !     LSNO   - land surface id number
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of warning message file
   !     WCNT1  - ???
   !     WCNT2  - ???
   !     FSD    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: sclu, sgrp

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     error/warn message cluster
   sclu = 308

   Fsd = Sosed / Slme

   IF (Fsd > 1.0) THEN
      !       issue a warning that the amount of eroded soil/sediment
      !       is more than the surface layer can supply, and that fsd
      !       has been arbitrarily reduced to 1.0
      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(Fsd)
      CALL omstr(Sosed)
      CALL omstr(Slme)
      sgrp = 2
      CALL omsg(Messu, Msgfl, sclu, sgrp, Wcnt1)
      Fsd = 1.0
   ELSE IF (Fsd < 1.0E-05) THEN
      !       issue a warning that the calculated value of fsd
      !       was < 1/100000, so it has been set to zero to avoid
      !       problems of continuity errors due to the use of single
      !       precision variables
      CALL omstd(Datim)
      CALL omsti(Lsno)
      CALL omstr(Fsd)
      CALL omstr(Sosed)
      CALL omstr(Slme)
      sgrp = 3
      CALL omsg(Messu, Msgfl, sclu, sgrp, Wcnt2)
      Fsd = 0.0
   END IF

END SUBROUTINE sdfrac


SUBROUTINE submov(Upcm, Flp, Fldp, Fao, Lscm, Ascm, Sscm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Move solutes with the water in the subsurface layers (lower
   !     and groundwater layers) and update storages

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Upcm
   REAL, INTENT(IN) :: Flp
   REAL, INTENT(IN) :: Fldp
   REAL, INTENT(IN) :: Fao
   REAL, INTENT(INOUT) :: Lscm
   REAL, INTENT(INOUT) :: Ascm
   REAL, INTENT(OUT), DIMENSION(3) :: Sscm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UPCM   - ???
   !     FLP    - ???
   !     FLDP   - ???
   !     FAO    - ???
   !     LSCM   - ???
   !     ASCM   - ???
   !     SSCM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: aocm, dummy, ldpcm, lpcm

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     units of fluxes are mass/area-ivl and storages are mass/area,
   !     i.e. lbs/acre for english units and kg/ha for metric units

   !     lower layer

   !     add solute percolated (leached) from the upper layer storage
   !     to the lower layer
   Lscm = Lscm + Upcm

   dummy = Flp + Fldp

   IF (Lscm > 1.0E-6 .AND. dummy > 0.0) THEN
      !       there is sufficient solute in the lower layer storage that is to
      !       be leached determine the amount percolated (leached) from the
      !       lower layer storage to the active groundwater storage
      lpcm = Lscm * Flp

      !       determine the amount percolated (leached) from the lower
      !       layer storage to the deep (inactive) groundwater sink
      ldpcm = Lscm * Fldp

      !       remove solutes leached from the lower layer
      Lscm = Lscm - (lpcm + ldpcm)
      !         adjust, in case round-off has made storage negative
      IF (Lscm < 0.0) Lscm = 0.0
   ELSE
      !       there is insufficient solute in the lower layer storage
      !       that is leached
      lpcm = 0.0
      ldpcm = 0.0
   END IF

   !     groundwater layer
   !     inactive groundwater is lost from the system
   !     add solute leached from the lower layer to the active
   !     groundwater storage
   Ascm = Ascm + lpcm

   IF (Ascm > 1.0E-6 .AND. Fao > 0.0) THEN
      !       there is sufficient solute in the active groundwater storage
      !       that is to be moved with water
      !       determine solute in active groundwater (baseflow) outflow
      aocm = Ascm * Fao

      !       remove outflow solutes from storage
      Ascm = Ascm - aocm
      !         adjust, in case round-off has made storage negative
      IF (Ascm < 0.0) Ascm = 0.0
   ELSE
      !       there is insufficient solute in the active groundwater
      !       storage that is moved with water
      aocm = 0.0
   END IF

   !     assign fluxes to "permanent" array
   Sscm(1) = lpcm
   Sscm(2) = ldpcm
   Sscm(3) = aocm

END SUBROUTINE submov


SUBROUTINE sv(Moistm, Soilm, Tcm, Xfix, Cmax, Xmax, Kf1, N1i, Lsno, Messu, Msgfl, Datim, Itmax, &
      & Cmid, Layid, Cmsu, Ecnt, Cmcy, Cmad)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the adsorption/desorption of chemicals by the
   !     single value freundlich method

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Soilm
   REAL, INTENT(IN) :: Tcm
   REAL, INTENT(IN) :: Xfix
   REAL, INTENT(IN) :: Cmax
   REAL, INTENT(IN) :: Xmax
   REAL, INTENT(IN) :: Kf1
   REAL, INTENT(IN) :: N1i
   INTEGER, INTENT(IN) :: Lsno
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Itmax
   CHARACTER(4), INTENT(IN), DIMENSION(5) :: Cmid
   CHARACTER(4), INTENT(IN) :: Layid
   REAL, INTENT(INOUT) :: Cmsu
   INTEGER, INTENT(INOUT) :: Ecnt
   REAL, INTENT(OUT) :: Cmcy
   REAL, INTENT(INOUT) :: Cmad

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MOISTM - ???
   !     SOILM  - ???
   !     TCM    - ???
   !     XFIX   - ???
   !     CMAX   - ???
   !     XMAX   - ???
   !     KF1    - ???
   !     N1I    - ???
   !     LSNO   - land surface id number
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     ITMAX  - ???
   !     CMID   - ???
   !     LAYID  - ???
   !     CMSU   - ???
   !     ECNT   - ???
   !     CMCY   - ???
   !     CMAD   - ???
   !     DATIM  - date and time of day

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: c, fixcap, maxad, maxsu, remcm, x

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL iter

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Moistm >= 0.001) THEN
      !       there is sufficient moisture for adsorption/desorption to occur

      !       determine the capacity of soil to fix the chemical in mass/area
      fixcap = Xfix * Soilm * 1.0E-06

      IF (Tcm > fixcap) THEN
         !         there is more chemical than the fixed capacity, so
         !         determine where the surplus resides

         !         calculate the maximum soluble and adsorbed chemical -
         !         units are mass/area
         maxsu = Cmax * Moistm * 1.0E-06
         maxad = Xmax * Soilm * 1.0E-06

         !         determine if maximum adsorption capacity and solubility
         !         have been reached
         remcm = Tcm - maxad - maxsu

         IF (remcm >= 0.0) THEN
            !           maximum adsorption capacity and solubilty have been
            !           reached, so solution and adsorbed forms are at capacity;
            !           the remaining chemical is considered to be in the
            !           crystalline form
            Cmad = maxad
            Cmsu = maxsu
            Cmcy = remcm
         ELSE
            !           total amount is less than amount needed to reach capacity.
            !           therefore, no crystalline form exists and adsorption/
            !           desorption amounts must be determined from
            !           the freundlich isotherm
            Cmcy = 0.0

            !           make initial estimate of the freundlich value for chemical
            !           concentration in solution(c) - units are ppm in solution
            IF (Cmsu > 0.0) THEN
               !             use current concentration
               c = (Cmsu * 1.0E06) / Moistm
            ELSE
               !             use maximum
               c = Cmax
            END IF

            !           find values on freundlich isotherm
            CALL iter(Tcm, Moistm, Soilm, Kf1, N1i, Xfix, Itmax, Cmid, Layid, Lsno, Messu, Msgfl, &
                  & Datim, fixcap, c, Ecnt, x)

            !           convert the freundlich isotherm concentration
            !           to mass/area units
            Cmad = x * Soilm * 1.0E-06
            IF (Cmad > Tcm) Cmad = Tcm
            Cmsu = Tcm - Cmad
         END IF
      ELSE
         !         there is insufficient chemical to fullfill the fixed capacity
         !         the fixed portion is part of the adsorbed phase
         Cmad = Tcm
         Cmcy = 0.0
         Cmsu = 0.0
      END IF
   ELSE
      !       insufficient moisture for adsorption/desorption to occur
      maxad = Xmax * Soilm * 1.0E-06
      IF (Tcm > maxad) THEN
         Cmad = maxad
         Cmcy = Tcm - maxad
      ELSE
         Cmad = Tcm
         Cmcy = 0.0
      END IF
      Cmsu = 0.0
   END IF

END SUBROUTINE sv


SUBROUTINE firord(Tmp, Moistm, Kds, Kad, Thkds, Thkad, Cmsu, Cmad, Ads, Des)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate the adsorption and desorption fluxes using
   !     temperature dependent first order kinetics
   !     internal units for first order reaction rate parameters
   !     (kds,kad) are per interval

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Tmp
   REAL, INTENT(IN) :: Moistm
   REAL, INTENT(IN) :: Kds
   REAL, INTENT(IN) :: Kad
   REAL, INTENT(IN) :: Thkds
   REAL, INTENT(IN) :: Thkad
   REAL, INTENT(IN) :: Cmsu
   REAL, INTENT(IN) :: Cmad
   REAL, INTENT(OUT) :: Ads
   REAL, INTENT(OUT) :: Des

   !  + + + ARGUMENT DEFINITIONS + + +
   !     TMP    - ???
   !     MOISTM - ???
   !     KDS    - ???
   !     KAD    - ???
   !     THKDS  - ???
   !     THKAD  - ???
   !     CMSU   - ???
   !     CMAD   - ???
   !     ADS    - ???
   !     DES    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: dif35, kadk, kdsk

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Tmp >= 0.0 .AND. Moistm >= 0.001) THEN
      !       soil layer temperature in deg c is warm enough, and soil
      !       moisture in mass/area is sufficient to adsorb/desorb

      IF (Tmp < 35.0) THEN
         !         soil layer temperature is less than optimum,
         !         modify inputted reaction rate parameter
         !         decrease inputted reaction rate parameter by use of the
         !         modified arrenhius equation
         dif35 = Tmp - 35.0
         kdsk = Kds * Thkds**dif35
         kadk = Kad * Thkad**dif35
      ELSE
         !         temperature is optimum,use inputted reaction rate parameter
         kdsk = Kds
         kadk = Kad
      END IF

      !       calculate the actual adsorption and desorption fluxes - units
      !       are mass/area-ivl
      Ads = Cmsu * kadk
      Des = Cmad * kdsk
   ELSE
      !       either soil temperature is too cold or the soil layer is
      !       too dry, zero fluxes
      Ads = 0.0
      Des = 0.0
   END IF

END SUBROUTINE firord


SUBROUTINE sedmov(Fsd, Sscm, Sdcm)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Move the chemical on/with sediment from the land surface

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Fsd
   REAL, INTENT(INOUT) :: Sscm
   REAL, INTENT(INOUT) :: Sdcm

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FSD    - ???
   !     SSCM   - ???
   !     SDCM   - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Sscm > 0.0) THEN
      !       there is sufficient chemical in the surface storage to
      !       be removed on or with the sediment

      !       determine the amount of the surface layer chemical
      !       removed on sediment - units are mass/area-ivl
      Sdcm = Sscm * Fsd

      !       remove from the surface layer
      Sscm = Sscm - Sdcm
   ELSE
      !       there is insufficient chemical to be removed from the
      !       surface storage on or with the sediment
      Sdcm = 0.0
   END IF

END SUBROUTINE sedmov


SUBROUTINE cyldpm(Messu, Msgfl, Uunits, Outlev, Nday, Soild, Ecount, Wiltpt, Ncrp, Crpdat, Crpday, &
      & Crpfrc)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read tables needed for yield-based plant uptake and compute
   !     fractions of each month's uptake for each crop.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(IN) :: Outlev
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   REAL, INTENT(IN), DIMENSION(4) :: Soild
   INTEGER, INTENT(INOUT) :: Ecount
   REAL, INTENT(INOUT), DIMENSION(4) :: Wiltpt
   INTEGER, INTENT(INOUT) :: Ncrp
   INTEGER, INTENT(INOUT), DIMENSION(4, 3) :: Crpdat
   INTEGER, INTENT(INOUT), DIMENSION(13, 3) :: Crpday
   REAL, INTENT(OUT), DIMENSION(13, 3) :: Crpfrc

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - ftn unit no. of message WDM file
   !     UUNITS - system of units   1-english, 2-metric
   !     OUTLEV - run interpreter output level
   !     NDAY   - number of days in each month
   !     SOILD  - depth of soil layer
   !     ECOUNT - count of errors in run interpreter
   !     WILTPT - wilting point for each soil layer
   !     NCRP   - number of crops per year, max 3
   !     CRPDAT - planting and harvesting dates (month/day) for each crop
   !     CRPDAY - number of days in a month that a crop is growing
   !     CRPFRC - fraction of monthly plant uptake for each crop

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, SAVE :: i0
   REAL, SAVE :: r0

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i, mth, nc
   INTEGER, DIMENSION(12) :: lnday
   INTEGER, DIMENSION(13) :: tcday

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA i0/0/
   DATA r0/0.0/

   !  + + + EXTERNALS + + +
   EXTERNAL ckcrdt, copyi, cropdt, solda2, zipi, zipr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF (Outlev > 2) THEN
      !       processing yield-based parameters message
      WRITE(Messu, 99001)

      !     + + + OUTPUT FORMATS + + +
      99001 FORMAT(/, " PARAMETERS TO BE USED FOR YIELD-BASED PLANT UPTAKE")
   END IF

   !     get wilting points - table-type soil-data2
   CALL solda2(Uunits, Wiltpt)
   !     convert from in/in or in/cm to inches
   DO i = 1, 4
      Wiltpt(i) = Wiltpt(i) * Soild(i)
   END DO

   !     get cropping data - table-type crop-dates
   CALL cropdt(Messu, Msgfl, Uunits, Ecount, Ncrp, Crpdat)

   !     calculate monthly crop fractions of plant uptake

   !     initialize variables
   i = 12
   CALL copyi(i, Nday, lnday)
   i = 13
   CALL zipi(i, i0, tcday)
   lnday(2) = 28
   i = 39
   CALL zipi(i, i0, Crpday)
   CALL zipr(i, r0, Crpfrc)

   !     compute crop days in month
   DO nc = 1, Ncrp
      mth = Crpdat(1, nc) - 1
      Loop_2_1: DO

         !       do-until loop - start with planting month
         mth = mth + 1
         !           wrap around end of year
         IF (mth > 12) mth = 1

         IF (mth == Crpdat(3, nc)) THEN
            !           month is harvest month - only go to end of season
            Crpday(mth, nc) = Crpdat(4, nc)
            !             compute leap year february as month 13
            IF (mth == 2) Crpday(13, nc) = Crpday(2, nc)
         ELSE
            !           season goes to end of month
            Crpday(mth, nc) = lnday(mth)
            !             compute leap year february as month 13
            IF (mth == 2) Crpday(13, nc) = 29
         END IF
         IF (mth == Crpdat(1, nc)) THEN
            !           month is planting month - subtract days before planting
            Crpday(mth, nc) = Crpday(mth, nc) - Crpdat(2, nc) + 1
            !             compute leap year february as month 13
            IF (mth == 2) Crpday(13, nc) = Crpday(2, nc) - Crpdat(2, nc) + 1
         END IF

         !         accumulate total crop days per month
         tcday(mth) = tcday(mth) + Crpday(mth, nc)
         !           compute leap year february as month 13
         IF (mth == 2) tcday(13) = tcday(13) + Crpday(13, nc)

         !       end of do-until loop - stop when reach harvest month
         IF (mth == Crpdat(3, nc)) EXIT Loop_2_1
      END DO Loop_2_1
   END DO

   !     compute fractions
   DO nc = 1, Ncrp
      DO mth = 1, 13
         IF (tcday(mth) == 0) THEN
            !           no uptake for month
            Crpfrc(mth, nc) = 0.0
         ELSE
            !           compute fraction
            Crpfrc(mth, nc) = float(Crpday(mth, nc)) / float(tcday(mth))
         END IF
      END DO
   END DO

END SUBROUTINE cyldpm


SUBROUTINE ckcrdt(Date1, Date2, Flag)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Check two dates in month/day format to determine order.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(2) :: Date1
   INTEGER, INTENT(IN), DIMENSION(2) :: Date2
   INTEGER, INTENT(OUT) :: Flag

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DATE1  - month and day of first date
   !     DATE2  - month and day of second date
   !     FLAG   - return value:
   !              1 - first date is before second
   !              0 - first date is same as second
   !             -1 - first date is after second

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: day1, day2, mon1, mon2

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   mon1 = Date1(1)
   mon2 = Date2(1)
   day1 = Date1(2)
   day2 = Date2(2)

   IF (mon1 < mon2) THEN
      !       first date is before
      Flag = 1
   ELSE IF (mon1 > mon2) THEN
      !       first date is before
      Flag = -1
      !       same month
   ELSE IF (day1 < day2) THEN
      !         first date is before
      Flag = 1
   ELSE IF (day1 > day2) THEN
      !         first date is before
      Flag = -1
   ELSE
      !         same day
      Flag = 0
   END IF

END SUBROUTINE ckcrdt


SUBROUTINE yuptgt(Delt60, Yr, Mon, Day, Ndays, Ncrp, Crpdat, Crpday, Crpfrc, Tuptgt, Uptfm, Suptm, &
      & Uuptm, Luptm, Auptm, Sputg, Uputg, Lputg, Aputg, Sdfc, Udfc, Ldfc, Adfc, Tdfc, &
      & Suptg, Uuptg, Luptg, Auptg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculates daily yield-based plant uptake targets for each soil
   !     layer based on user-specified monthly fractions of the annual
   !     target and a trapezoidal function to interpolate between months.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Ncrp
   INTEGER, INTENT(IN), DIMENSION(4, 3) :: Crpdat
   INTEGER, INTENT(IN), DIMENSION(13, 3) :: Crpday
   REAL, INTENT(IN), DIMENSION(13, 3) :: Crpfrc
   REAL, INTENT(IN) :: Tuptgt
   REAL, INTENT(IN), DIMENSION(12) :: Uptfm
   REAL, INTENT(IN), DIMENSION(12) :: Suptm
   REAL, INTENT(IN), DIMENSION(12) :: Uuptm
   REAL, INTENT(IN), DIMENSION(12) :: Luptm
   REAL, INTENT(IN), DIMENSION(12) :: Auptm
   REAL, INTENT(INOUT) :: Sputg
   REAL, INTENT(INOUT) :: Uputg
   REAL, INTENT(INOUT) :: Lputg
   REAL, INTENT(INOUT) :: Aputg
   REAL, INTENT(OUT) :: Sdfc
   REAL, INTENT(OUT) :: Udfc
   REAL, INTENT(OUT) :: Ldfc
   REAL, INTENT(OUT) :: Adfc
   REAL, INTENT(OUT) :: Tdfc
   REAL, INTENT(INOUT) :: Suptg
   REAL, INTENT(INOUT) :: Uuptg
   REAL, INTENT(INOUT) :: Luptg
   REAL, INTENT(INOUT) :: Auptg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT60 - simulation time interval in hours
   !     YR     - current year
   !     MON    - current month
   !     DAY    - current day of month
   !     NDAYS  - number of days in current month
   !     NCRP   - number of crops per year
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     CRPDAY - number of days in month that each crop is growing
   !     CRPFRC - fraction of monthly target plant uptake for each crop
   !     TUPTGT - total annual target plant uptake
   !     UPTFM  - fraction of annual target plant uptake applied to each month
   !     SUPTM  - fraction of monthly target plant uptake from surface soil layer
   !     UUPTM  - fraction of monthly target plant uptake from upper soil layer
   !     LUPTM  - fraction of monthly target plant uptake from lower soil layer
   !     AUPTM  - fraction of monthly target plant uptake from active groundwater
   !              layer
   !     SPUTG  - daily target plant uptake on last day of previous month for
   !              surface soil layer
   !     UPUTG  - daily target plant uptake on last day of previous month for
   !              upper soil layer
   !     LPUTG  - daily target plant uptake on last day of previous month for
   !              lower soil layer
   !     APUTG  - daily target plant uptake on last day of previous month for
   !              active groundwater layer
   !     SUPTG  - current interval target plant uptake from surface soil layer
   !     UUPTG  - current interval target plant uptake from upper soil layer
   !     LUPTG  - current interval target plant uptake from lower soil layer
   !     AUPTG  - current interval target plant uptake from active groundwater
   !              layer
   !     SDFC   - cumulative plant uptake deficit from surface soil layer
   !     UDFC   - cumulative plant uptake deficit from upper soil layer
   !     LDFC   - cumulative plant uptake deficit from lower soil layer
   !     ADFC   - cumulative plant uptake deficit from active groundwater layer
   !     TDFC   - cumulative plant uptake deficit from all layers

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: curday, icrop, lpyrfg

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL crpsel, lpyear, yuplay

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     determine current crop
   CALL crpsel(Mon, Day, Crpdat, Ncrp, icrop)

   IF (icrop == 0) THEN
      !       no active crop - reset previous and current targets and deficits
      Sputg = 0.0
      Uputg = 0.0
      Lputg = 0.0
      Aputg = 0.0
      Suptg = 0.0
      Uuptg = 0.0
      Luptg = 0.0
      Auptg = 0.0
      Sdfc = 0.0
      Udfc = 0.0
      Ldfc = 0.0
      Adfc = 0.0
      Tdfc = 0.0
   ELSE
      !       compute interval targets

      !       find current day of season this month
      IF (Mon == Crpdat(1, icrop)) THEN
         !         planting took place earlier this month
         curday = Day - Crpdat(2, icrop) + 1
      ELSE
         !         season began before current month
         curday = Day
      END IF

      !       determine if current year is a leap year
      CALL lpyear(Yr, lpyrfg)

      !       find target for surface layer
      CALL yuplay(Delt60, lpyrfg, Mon, Day, curday, Ndays, icrop, Crpdat, Crpday, Crpfrc, Tuptgt, &
            & Uptfm, Suptm, Sputg, Suptg)
      !       find target for upper layer
      CALL yuplay(Delt60, lpyrfg, Mon, Day, curday, Ndays, icrop, Crpdat, Crpday, Crpfrc, Tuptgt, &
            & Uptfm, Uuptm, Uputg, Uuptg)
      !       find target for lower layer
      CALL yuplay(Delt60, lpyrfg, Mon, Day, curday, Ndays, icrop, Crpdat, Crpday, Crpfrc, Tuptgt, &
            & Uptfm, Luptm, Lputg, Luptg)
      !       find target for active groundwater layer
      CALL yuplay(Delt60, lpyrfg, Mon, Day, curday, Ndays, icrop, Crpdat, Crpday, Crpfrc, Tuptgt, &
            & Uptfm, Auptm, Aputg, Auptg)

   END IF

END SUBROUTINE yuptgt


SUBROUTINE yuplay(Delt60, Lpyrfg, Mon, Day, Curday, Ndays, Icrop, Crpdat, Crpday, Crpfrc, Tuptgt, &
      & Uptfm, Uptm, Putg, Uptg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculates daily yield-based plant uptake targets for a soil
   !     layer based on user-specified monthly fractions of the annual
   !     target and a trapezoidal function to interpolate between months.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Lpyrfg
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Curday
   INTEGER, INTENT(IN) :: Ndays
   INTEGER, INTENT(IN) :: Icrop
   INTEGER, INTENT(IN), DIMENSION(4, 3) :: Crpdat
   INTEGER, INTENT(IN), DIMENSION(13, 3) :: Crpday
   REAL, INTENT(IN), DIMENSION(13, 3) :: Crpfrc
   REAL, INTENT(IN) :: Tuptgt
   REAL, INTENT(IN), DIMENSION(12) :: Uptfm
   REAL, INTENT(IN), DIMENSION(12) :: Uptm
   REAL, INTENT(INOUT) :: Putg
   REAL, INTENT(INOUT) :: Uptg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT60 - simulation time interval in hours
   !     MON    - current month
   !     DAY    - current day of month
   !     CURDAY - current day of season this month
   !     NDAYS  - number of days in current month
   !     ICROP  - index of current crop
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     CRPDAY - number of days in month that each crop is growing
   !     CRPFRC - fraction of monthly target plant uptake for each crop
   !     TUPTGT - total annual target plant uptake
   !     UPTFM  - fraction of annual target plant uptake applied to each month
   !     UPTM   - fraction of monthly target plant uptake from soil layer
   !     PUTG   - daily target plant uptake on last day of previous month for
   !              soil layer
   !     UPTG   - current interval target plant uptake from soil layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(31), SAVE :: sumday

   !  + + + LOCAL VARIABLES + + +
   REAL :: deltgt, montgt
   INTEGER :: lndays, mth

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA sumday/1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 66, 78, 91, 105, 120, 136, 153, 171, 190, 210, &
         & 231, 253, 276, 300, 325, 351, 378, 406, 435, 465, 496/

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     calculate monthly target
   montgt = Tuptgt * Uptfm(Mon) * Uptm(Mon) * Crpfrc(Mon, Icrop)

   !     find daily change in monthly target
   IF ((Lpyrfg == 1) .AND. (Mon == 2)) THEN
      !       use month 13 for 29-day february
      mth = 13
      lndays = 29
   ELSE
      !       use current month
      mth = Mon
      lndays = Ndays
   END IF
   deltgt = (montgt - Putg * Crpday(mth, Icrop)) / sumday(Crpday(mth, Icrop))

   !     find daily target
   Uptg = Putg + Curday * deltgt
   !       cut off uptake
   IF (Uptg < 0.0) Uptg = 0.0

   !     update daily target at end of previous month
   IF ((Mon == Crpdat(3, Icrop)) .AND. (Day == Crpdat(4, Icrop))) THEN
      !       today is harvest day - reset previous target to zero
      Putg = 0.0
   ELSE IF (Day == lndays) THEN
      !       today is last day of month - this becomes previous target
      Putg = Uptg
   END IF

   !     convert from daily target to interval target
   Uptg = Uptg * Delt60 / 24.0

END SUBROUTINE yuplay


SUBROUTINE yupini(Delt60, Yr, Mon, Day, Nday, Ncrp, Crpdat, Crpday, Crpfrc, Tuptgt, Uptfm, Suptm, &
      & Uuptm, Luptm, Auptm, Sputg, Uputg, Lputg, Aputg)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Calculate initial values of the daily plant uptake target on
   !     last day of previous month.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Delt60
   INTEGER, INTENT(IN) :: Yr
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN), DIMENSION(12) :: Nday
   INTEGER, INTENT(IN) :: Ncrp
   INTEGER, INTENT(IN), DIMENSION(4, 3) :: Crpdat
   INTEGER, INTENT(IN), DIMENSION(13, 3) :: Crpday
   REAL, INTENT(IN), DIMENSION(13, 3) :: Crpfrc
   REAL, INTENT(IN) :: Tuptgt
   REAL, INTENT(IN), DIMENSION(12) :: Uptfm
   REAL, INTENT(IN), DIMENSION(12) :: Suptm
   REAL, INTENT(IN), DIMENSION(12) :: Uuptm
   REAL, INTENT(IN), DIMENSION(12) :: Luptm
   REAL, INTENT(IN), DIMENSION(12) :: Auptm
   REAL, INTENT(INOUT) :: Sputg
   REAL, INTENT(INOUT) :: Uputg
   REAL, INTENT(INOUT) :: Lputg
   REAL, INTENT(INOUT) :: Aputg

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DELT60 - simulation time interval in hours
   !     YR     - current year
   !     MON    - current month
   !     DAY    - current day of month
   !     NDAY   - number of days in each month
   !     NCRP   - number of crops per year
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     CRPDAY - number of days in month that each crop is growing
   !     CRPFRC - fraction of monthly target plant uptake for each crop
   !     TUPTGT - total annual target plant uptake
   !     UPTFM  - fraction of annual target plant uptake applied to each month
   !     SUPTM  - fraction of monthly target plant uptake from surface soil layer
   !     UUPTM  - fraction of monthly target plant uptake from upper soil layer
   !     LUPTM  - fraction of monthly target plant uptake from lower soil layer
   !     AUPTM  - fraction of monthly target plant uptake from active groundwater
   !              layer
   !     SPUTG  - daily target plant uptake on last day of previous month for
   !              surface soil layer
   !     UPUTG  - daily target plant uptake on last day of previous month for
   !              upper soil layer
   !     LPUTG  - daily target plant uptake on last day of previous month for
   !              lower soil layer
   !     APUTG  - daily target plant uptake on last day of previous month for
   !              active groundwater layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: adfc, auptg, ldfc, luptg, sdfc, suptg, tdfc, udfc, uuptg
   INTEGER :: icrop, lday, lpyrfg, mth, pday, pmon, year

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL crpsel, lpyear, yuptgt

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     deficits and previous targets are all zero during off-season
   Sputg = 0.0
   Uputg = 0.0
   Lputg = 0.0
   Aputg = 0.0
   sdfc = 0.0
   udfc = 0.0
   ldfc = 0.0
   adfc = 0.0
   tdfc = 0.0

   !     determine which crop is in effect at beginning of run
   CALL crpsel(Mon, Day, Crpdat, Ncrp, icrop)

   IF (icrop > 0) THEN
      !       run starts during a crop season - trace uptake targets
      !       from beginning of season

      pmon = Crpdat(1, icrop)
      pday = Crpdat(2, icrop)
      IF ((Mon > pmon) .OR. ((Mon == pmon) .AND. (Day >= pday))) THEN
         !         season began same calendar year
         year = Yr
      ELSE
         !         season began previous calendar year
         year = Yr - 1
      END IF

      mth = pmon - 1
      !       determine if current year is a leap year
      CALL lpyear(year, lpyrfg)
      Loop_1_1: DO
         !       do-until loop
         mth = mth + 1
         IF (mth > 12) THEN
            !           wrap around end of year
            mth = 1
            year = year + 1
            !           determine if current year is a leap year
            CALL lpyear(year, lpyrfg)
         END IF
         IF (mth/=Mon) THEN
            !           calculate interval targets for last day of month
            IF (mth/=2) THEN
               !             use natural end of month
               lday = Nday(mth)
               !             february is special case
            ELSE IF (lpyrfg == 1) THEN
               !               long february
               lday = 29
            ELSE
               !               regular february
               lday = 28
            END IF
            CALL yuptgt(Delt60, year, mth, lday, lday, Ncrp, Crpdat, Crpday, Crpfrc, Tuptgt, &
                  & Uptfm, Suptm, Uuptm, Luptm, Auptm, Sputg, Uputg, Lputg, Aputg, sdfc, udfc, &
                  & ldfc, adfc, tdfc, suptg, uuptg, luptg, auptg)
         END IF
         !       end do-until
         IF (mth == Mon) EXIT Loop_1_1
      END DO Loop_1_1

   END IF

END SUBROUTINE yupini


SUBROUTINE crpsel(Mon, Day, Crpdat, Ncrp, Icrop)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Determines which, if any, of the current crop seasons
   !     includes the current day and month.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Mon
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN), DIMENSION(4, 3) :: Crpdat
   INTEGER, INTENT(IN) :: Ncrp
   INTEGER, INTENT(INOUT) :: Icrop

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MON    - current month
   !     DAY    - current day of month
   !     CRPDAT - month/day of planting and harvesting for each crop
   !     NCRP   - number of crops per year
   !     ICROP  - index of current crop; or zero if none is current

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: hday, hmon, i, pday, pmon

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   Icrop = 0

   IF (Ncrp > 0) THEN
      !       check which crop is active
      i = 0
      Loop_1_1: DO
         i = i + 1
         pmon = Crpdat(1, i)
         pday = Crpdat(2, i)
         hmon = Crpdat(3, i)
         hday = Crpdat(4, i)
         IF ((pmon < hmon) .OR. ((pmon == hmon) .AND. (pday < hday))) THEN
            !           season does not cross year boundary
            IF ((Mon > pmon) .AND. (Mon < hmon)) THEN
               !             whole current month is in season
               Icrop = i
            ELSE IF ((Mon == pmon) .AND. (Mon == hmon)) THEN
               !             whole season is in current month
               !               current day is in season
               IF ((Day >= pday) .AND. (Day <= hday)) Icrop = i
            ELSE IF ((Mon == pmon) .AND. (Day >= pday)) THEN
               !             current day is after planting this month
               Icrop = i
            ELSE IF ((Mon == hmon) .AND. (Day <= hday)) THEN
               !             current day is before harvesting this month
               Icrop = i
            END IF
            !           season crosses year boundary
         ELSE IF ((Mon > pmon) .OR. (Mon < hmon)) THEN
            !             whole current month is in season
            Icrop = i
         ELSE IF ((Mon == pmon) .AND. (Mon == hmon)) THEN
            !             whole off-season is in current month
            !               current day is in season
            IF ((Day >= pday) .OR. (Day <= hday)) Icrop = i
         ELSE IF ((Mon == pmon) .AND. (Day >= pday)) THEN
            !             current day is after planting this month
            Icrop = i
         ELSE IF ((Mon == hmon) .AND. (Day <= hday)) THEN
            !             current day is before harvesting this month
            Icrop = i
         END IF
         !       end do-until loop
         IF ((Icrop/=0) .OR. (i >= Ncrp)) EXIT Loop_1_1
      END DO Loop_1_1

   END IF

END SUBROUTINE crpsel


SUBROUTINE solda2(Uunits, Wiltpt)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get soil wilting points - table-type soil-data2

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(OUT), DIMENSION(4) :: Wiltpt

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UUNITS - system of units   1-english, 2-metric
   !     WILTPT - wilting point for each soil layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nval, tbno, tbsb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tbno = 28
   tbsb = 1
   nval = 4
   CALL rtable(tbno, tbsb, nval, Uunits, Wiltpt)

END SUBROUTINE solda2


SUBROUTINE solda3(Uunits, Fdcap)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Get soil field capacities - table-type soil-data3

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Uunits
   REAL, INTENT(OUT), DIMENSION(4) :: Fdcap

   !  + + + ARGUMENT DEFINITIONS + + +
   !     UUNITS - system of units   1-english, 2-metric
   !     FDCAP  - field capacity for each soil layer

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: nval, tbno, tbsb

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL rtable

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   tbno = 29
   tbsb = 1
   nval = 4
   CALL rtable(tbno, tbsb, nval, Uunits, Fdcap)

END SUBROUTINE solda3


SUBROUTINE cropdt(Messu, Msgfl, Uunits, Ecount, Ncrp, Crpdat)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Read dates for cropping seasons

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN) :: Uunits
   INTEGER, INTENT(INOUT) :: Ecount
   INTEGER, INTENT(INOUT) :: Ncrp
   INTEGER, INTENT(INOUT), DIMENSION(4, 3) :: Crpdat

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - ftn unit no. of message WDM file
   !     UUNITS - system of units   1-english, 2-metric
   !     ECOUNT - count of errors in run interpreter
   !     NCRP   - number of crops per year, max 3
   !     CRPDAT - planting and harvesting dates (month/day) for each crop

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: hfg, i, j, jj, lapfg, nval, pfg, sclu, sgrp, tbno, tbsb, wrapfg
   INTEGER, DIMENSION(13) :: ival

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL ckcrdt, itable, omsg, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 308

   !     get cropping data - table-type crop-dates
   tbno = 30
   tbsb = 1
   nval = 13
   CALL itable(tbno, tbsb, nval, Uunits, ival)
   Ncrp = ival(1)
   DO j = 1, 3
      DO i = 1, 4
         Crpdat(i, j) = ival(4 * (j - 1) + i + 1)
      END DO
   END DO

   !     check crop dates for consistency - no overlaps
   DO j = 1, Ncrp
      CALL ckcrdt(Crpdat(1, j), Crpdat(3, j), wrapfg)
      !       check for overlap with later crops
      DO jj = j + 1, Ncrp
         lapfg = 0
         !         check both planting and harvesting dates
         DO i = 1, 3, 2
            CALL ckcrdt(Crpdat(i, jj), Crpdat(1, j), pfg)
            CALL ckcrdt(Crpdat(3, j), Crpdat(i, jj), hfg)
            IF ((pfg == 0) .OR. (hfg == 0)) THEN
               !             one or more terminal dates coincides
               lapfg = 1
            ELSE IF (wrapfg/=-1) THEN
               !             season doesn't wrap around end of year
               !               terminal date is inside season
               IF ((pfg == -1) .AND. (hfg == -1)) lapfg = 1
            ELSE IF (wrapfg == -1) THEN
               !             season does wrap around end of year
               !               terminal date is inside season
               IF ((pfg == -1) .OR. (hfg == -1)) lapfg = 1
            END IF
         END DO

         IF (lapfg == 1) THEN
            !           error - two seasons overlap
            CALL omsti(j)
            CALL omsti(Crpdat(1, j))
            CALL omsti(Crpdat(2, j))
            CALL omsti(Crpdat(3, j))
            CALL omsti(Crpdat(4, j))
            CALL omsti(jj)
            CALL omsti(Crpdat(1, jj))
            CALL omsti(Crpdat(2, jj))
            CALL omsti(Crpdat(3, jj))
            CALL omsti(Crpdat(4, jj))
            sgrp = 5
            CALL omsg(Messu, Msgfl, sclu, sgrp, Ecount)
         END IF
      END DO
   END DO

END SUBROUTINE cropdt
