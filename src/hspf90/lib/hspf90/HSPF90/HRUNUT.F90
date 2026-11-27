SUBROUTINE accvec(Dim, Frmvec, Tovec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Add the elements of FRMVEC to the corresponding elements of
   !     TOVEC.  Both vectors of dimension dim are one dimensional.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dim
   REAL, INTENT(IN), DIMENSION(Dim) :: Frmvec
   REAL, INTENT(INOUT), DIMENSION(Dim) :: Tovec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DIM    - ???
   !     FRMVEC - ???
   !     TOVEC  - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Dim
      Tovec(i) = Tovec(i) + Frmvec(i)
   END DO

END SUBROUTINE accvec


SUBROUTINE balchk(Optyp, Opno, Datim, Messu, Printu, Msgfl, Stors, Stor, Matin, Matdif, Unitid, &
      & Hdrfg, Wcount)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Perform a material balance check and report the result.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Opno
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Printu
   INTEGER, INTENT(IN) :: Msgfl
   REAL, INTENT(IN) :: Stors
   REAL, INTENT(IN) :: Stor
   REAL, INTENT(IN) :: Matin
   REAL, INTENT(IN) :: Matdif
   CHARACTER(8), INTENT(IN) :: Unitid
   INTEGER, INTENT(IN) :: Hdrfg
   INTEGER, INTENT(INOUT) :: Wcount

   !  + + + ARGUMENT DEFINITIONS + + +
   !     OPTYP  - operation type
   !     OPNO   - operation number
   !     DATIM  - date and time of day
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     PRINTU - fortran unit number on which to print output
   !     MSGFL  - fortran unit number of HSPF message file
   !     STORS  - storage of material at start of print interval
   !     STOR   - storage of material at end of print interval
   !     MATIN  - total inflow of material during print interval
   !     MATDIF - net inflow(in-out) of material during print interval
   !     UNITID - units of reference value
   !     HDRFG  - flag indicating whether to print header - 1=yes else no
   !     WCOUNT - count of times this message has been produced

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +
   CHARACTER(6), DIMENSION(3), SAVE :: coptyp

   !  + + + LOCAL VARIABLES + + +
   CHARACTER(1), DIMENSION(6, 3) :: copty1
   REAL :: error, pcterr, refval, relerr
   INTEGER :: i6, sclu, sgrp

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(coptyp, copty1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA coptyp/"PERLND", "IMPLND", "RCHRES"/

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omstd, omsti, omstr

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   !     the "reference" value is taken as the sum of initial storage
   !     and inflow because, at one extreme, storage might completely
   !     dominate throughput over a printout interval, and at the
   !     other extreme, the reverse might be the case
   i6 = 6
   refval = Stors + Matin
   error = (Stor - Stors) - Matdif
   IF (refval > 0.0) THEN
      !       compute relative error
      relerr = error / refval
      pcterr = 100.0 * relerr
   ELSE
      !       cannot compute
      relerr = 0.0
      pcterr = 0.0
   END IF

   IF (Printu > 0) THEN
      !       write to output file
      IF (Hdrfg == 1) THEN
         !         write header
         WRITE(Printu, 99001) Unitid

         !     + + + OUTPUT FORMATS + + +
         99001 FORMAT(/, "   BALANCE", 22X, "% ERROR IN ", a8)
      END IF
      WRITE(Printu, 99002) pcterr, refval
      99002 FORMAT(29X, f10.3, 2X, 1PE10.3)
   END IF

   IF (abs(relerr) > 0.001) THEN
      !       issue a warning
      CALL omstd(Datim)
      CALL omstc(i6, copty1(1, Optyp))
      CALL omsti(Opno)
      CALL omstr(relerr)
      CALL omstr(Stors)
      CALL omstr(Stor)
      CALL omstr(Matin)
      CALL omstr(Matdif)
      sclu = 238
      sgrp = 1
      CALL omsg(Messu, Msgfl, sclu, sgrp, Wcount)
   END IF

END SUBROUTINE balchk


FUNCTION dayval(Mval1, Mval2, Day, Ndays)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Linearly interpolate a value for this day (DAYVAL), given
   !     values for the start of this month and next month (MVAL1 and
   !     MVAL2).  ndays is the number of days in this month.

   !  + + + DUMMY ARGUMENTS + + +
   REAL, INTENT(IN) :: Mval1
   REAL, INTENT(IN) :: Mval2
   INTEGER, INTENT(IN) :: Day
   INTEGER, INTENT(IN) :: Ndays

   !  + + + ARGUMENT DEFINITIONS + + +
   !     MVAL1  - ???
   !     MVAL2  - ???
   !     DAY    - day of month
   !     NDAYS  - no. of days in this month

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   REAL :: rday, rndays

   !  + + + FUNCTIONS + + +
   REAL :: dayval

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   rday = float(Day)
   rndays = float(Ndays)
   dayval = Mval1 + (Mval2 - Mval1) * (rday - 1) / rndays

END FUNCTION dayval


SUBROUTINE trnvec(Dim, From, Facta, Factb, To)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Multiply the elements of a vector FROM, with dimension DIM, by
   !     FACTA and add FACTB.  Store the results in a vector to of
   !     similar size, i.e. perform a linear transform.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dim
   REAL, INTENT(IN), DIMENSION(Dim) :: From
   REAL, INTENT(IN) :: Facta
   REAL, INTENT(IN) :: Factb
   REAL, INTENT(OUT), DIMENSION(Dim) :: To

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DIM    - ???
   !     FROM   - ???
   !     FACTA  - ???
   !     FACTB  - ???
   !     TO     - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   IF ((abs(Factb)) <= 0.0) THEN
      !       factb is zero
      IF ((abs(Facta - 1.0)) >= 1.0E-5) THEN
         !         facta is not unity
         DO i = 1, Dim
            IF (From(i) > -1.0E+29) THEN
               !             transform value
               To(i) = From(i) * Facta
            ELSE
               !             value is undefined - leave alone
               To(i) = From(i)
            END IF
         END DO
      ELSE
         !         facta is unity
         DO i = 1, Dim
            To(i) = From(i)
         END DO
      END IF
      !       factb must be added
   ELSE IF ((abs(Facta - 1.0)) >= 1.0E-5) THEN
      !         facta is not unity
      DO i = 1, Dim
         IF (From(i) > -1.0E+29) THEN
            !             transform value
            To(i) = From(i) * Facta + Factb
         ELSE
            !             value is undefined - leave alone
            To(i) = From(i)
         END IF
      END DO
   ELSE
      !         facta is unity
      DO i = 1, Dim
         IF (From(i) > -1.0E+29) THEN
            !             transform value
            To(i) = From(i) + Factb
         ELSE
            !             value is undefined - leave alone
            To(i) = From(i)
         END IF
      END DO
   END IF

END SUBROUTINE trnvec


SUBROUTINE setvec(Dim, Value, Vec)
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Assign the value VALUE to all the elements of a vector VEC.
   !     Dimension is DIM.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Dim
   REAL, INTENT(IN) :: Value
   REAL, INTENT(OUT), DIMENSION(Dim) :: Vec

   !  + + + ARGUMENT DEFINITIONS + + +
   !     DIM    - ???
   !     VALUE  - ???
   !     VEC    - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: i

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   DO i = 1, Dim
      Vec(i) = Value
   END DO

END SUBROUTINE setvec


SUBROUTINE hreqts(Flagpt, Ivl1, Reqfg, Messu, Msgfl, Datim, Optyp, Optno, Tsnam, Tssub, Secnam, &
      & Msecnm, Opfgnm, Flgval, Value)
   USE hspf_scratch_state, ONLY: &
         pad
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Fetches value of a required timeseries, or generates an error
   !     message and returns -999.0 if the flag pointer is not set.

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Flagpt
   INTEGER, INTENT(IN) :: Ivl1
   INTEGER, INTENT(IN) :: Reqfg
   INTEGER, INTENT(IN) :: Messu
   INTEGER, INTENT(IN) :: Msgfl
   INTEGER, INTENT(IN), DIMENSION(5) :: Datim
   CHARACTER(6), INTENT(IN) :: Optyp
   INTEGER, INTENT(IN) :: Optno
   CHARACTER(6), INTENT(IN) :: Tsnam
   INTEGER, INTENT(IN), DIMENSION(2) :: Tssub
   CHARACTER(6), INTENT(IN) :: Secnam
   CHARACTER(6), INTENT(IN) :: Msecnm
   CHARACTER(6), INTENT(IN) :: Opfgnm
   INTEGER, INTENT(IN) :: Flgval
   REAL, INTENT(OUT) :: Value

   !  + + + ARGUMENT DEFINITIONS + + +
   !     FLAGPT - flag pointer
   !     IVL1   - interval pointer
   !     REQFG  - flag indicating when timeseries is required
   !                   1 - always when operation is on
   !                   2 - always when section is on
   !                   3 - only when another certain section is off
   !                   4 - only when a flag set to a certain value
   !                   5 - only when both 3 and 4 are true
   !                   6 - only when another timeseries is requested
   !     MESSU  - ftn unit no. to be used for printout of messages
   !     MSGFL  - fortran unit number of HSPF message file
   !     DATIM  - date and time of day
   !     OPTYP  - operation type
   !     OPTNO  - operation number
   !     TSNAM  - name of timeseries
   !     TSSUB  - timeseries subscripts
   !     SECNAM - name of module section containing t.s.
   !     MSECNM - name of turned-off module section making t.s. required
   !     OPFGNM - name of option flag or other t.s. making t.s. required
   !     FLGVAL - value of option flag making t.s. required
   !     VALUE  - new value of timeseries

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: ecount, i, sclu, sgrp
   CHARACTER(6) :: obuff
   CHARACTER(1), DIMENSION(6) :: obuff1

   !  + + + EQUIVALENCES + + +
   EQUIVALENCE(obuff, obuff1)

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +
   EXTERNAL omsg, omstc, omstd, omsti

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   sclu = 238
   ecount = 0

   IF (Flagpt >= 1) THEN
      !       timeseries has been supplied
      Value = PAd(Flagpt + Ivl1)
   ELSE
      !       required timeseries is missing
      CALL omstd(Datim)
      i = 6
      obuff = Optyp
      CALL omstc(i, obuff1)
      CALL omsti(Optno)
      obuff = Tsnam
      CALL omstc(i, obuff1)
      CALL omsti(Tssub(1))
      CALL omsti(Tssub(2))
      IF (Reqfg == 1) THEN
         !         timeseries is always required by the operation
      ELSE IF (Reqfg == 2) THEN
         !         timeseries is always required by the section
         obuff = Secnam
         CALL omstc(i, obuff1)
      ELSE IF (Reqfg == 3) THEN
         !         timeseries is required when missing section turned off
         obuff = Secnam
         CALL omstc(i, obuff1)
         obuff = Msecnm
         CALL omstc(i, obuff1)
      ELSE IF (Reqfg == 4) THEN
         !         timeseries is required when option flag is set
         obuff = Secnam
         CALL omstc(i, obuff1)
         obuff = Opfgnm
         CALL omstc(i, obuff1)
         CALL omsti(Flgval)
      ELSE IF (Reqfg == 5) THEN
         !         timeseries is required when option flag is set plus a
         !         missing section turned off
         obuff = Secnam
         CALL omstc(i, obuff1)
         obuff = Msecnm
         CALL omstc(i, obuff1)
         obuff = Opfgnm
         CALL omstc(i, obuff1)
         CALL omsti(Flgval)
      ELSE IF (Reqfg == 6) THEN
         !         timeseries is required when another timeseries is requested
         obuff = Secnam
         CALL omstc(i, obuff1)
         obuff = Msecnm
         CALL omstc(i, obuff1)
         obuff = Opfgnm
         CALL omstc(i, obuff1)
      END IF
      sgrp = 10 + Reqfg
      CALL omsg(Messu, Msgfl, sclu, sgrp, ecount)
      Value = -999.0
   END IF

END SUBROUTINE hreqts
