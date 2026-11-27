SUBROUTINE zofset(Jul, Itime, Intl, Iflag, Iofs)
   USE, INTRINSIC :: iso_fortran_env, ONLY: INT32
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER(KIND=INT32), INTENT(OUT) :: Jul
   INTEGER, INTENT(INOUT) :: Itime
   INTEGER(KIND=INT32), INTENT(IN) :: Intl
   INTEGER, INTENT(INOUT) :: Iflag
   INTEGER(KIND=INT32), INTENT(OUT) :: Iofs
   !
   ! Local variable declarations
   !
   INTEGER(KIND=INT32) :: i, j, jl, jofs, ntime
   INTEGER :: id, im, itim, iy, nday
   INTEGER, EXTERNAL :: idaywk, inctim, jliymd
   INTEGER(KIND=INT32), EXTERNAL :: iymdjl
   EXTERNAL datcll
   !
   ! End of declarations
   !

   !     Determine the time offset for regular interval
   !     time-series data.

   !     Written by Bill Charley, HEC.

   !     INTEGER*6 NTIME

   IF (Intl > 1440) THEN

      ntime = Itime
      CALL datcll(Jul, ntime, jl, itim)
      IF (Intl == 10080) THEN

         !     WEEKLY DATA
         nday = idaywk(jl)
         IF ((nday/=7) .OR. (itim/=1440)) THEN

            !     WEEKLY DATA, OFF INTERVAL
            jofs = ((nday - 1) * 1440) + itim
            IF (jofs/=0) THEN
               ntime = itim + Intl - jofs
               CALL datcll(jl, ntime, jl, itim)
            END IF
         ELSE
            jofs = 0
         END IF
      ELSE
         i = jl + 1
         i = jliymd(i, iy, im, id)
         IF (Intl > 50000) THEN

            !     YEARLY DATA
            IF (itim/=1440) GOTO 300
            IF ((id/=1) .OR. (im/=1)) GOTO 300
            jofs = 0
         ELSE

            !     CHECK TO SEE IF ON INTERVAL
            IF (itim/=1440) GOTO 200
            IF (id/=1) GOTO 200
            jofs = 0
         END IF
      END IF
   ELSE

      !     Compute time offset (as JOFS)
      i = Intl + Itime
      j = i / Intl
      jofs = i - (j * Intl)
      IF (Iflag <= 1) Iofs = jofs
      !     Compute only?
      IF (Iflag == 0) RETURN

      !     Update time to standard
      ntime = Itime
      IF (jofs/=0) ntime = ntime + Intl - jofs
      CALL datcll(Jul, ntime, Jul, Itime)
      IF (Iflag/=2) RETURN

      !     Adjust according to offset read in
      IF (Iofs/=0) THEN
         ntime = ntime - Intl + Iofs
         CALL datcll(Jul, ntime, Jul, Itime)
      END IF
      RETURN
   END IF
   100 IF (Iflag <= 1) Iofs = jofs
   IF (Iflag == 0) RETURN
   Jul = jl
   Itime = itim
   IF ((Iflag == 2) .AND. (Iofs/=0)) THEN
      !     DECREMENT THE DATE/TIME ONE PERIOD, THEN ADD OFFSET
      i = inctim(Intl, 0, -1, Jul, Itime, jl, itim)
      ntime = itim + Iofs
      CALL datcll(jl, ntime, Jul, Itime)
   END IF
   RETURN

   !     MONTHLY DATA, OFF INTERVAL
   200 i = jliymd(jl, iy, im, id)
   j = id - 1
   i = j * 1440
   jofs = i + itim
   IF (id >= 28) jofs = 0
   jl = iymdjl(iy, im, 1)
   i = inctim(Intl, 0, 1, jl, 0, jl, itim)
   GOTO 100

   !     YEARLY DATA, OFF INTERVAL
   300 i = jliymd(jl, iy, im, id)
   i = iymdjl(iy, 1, 1)
   jofs = ((jl - i) * 1440) + itim
   IF ((im == 12) .AND. (id >= 30)) jofs = 0
   i = inctim(Intl, 0, 1, i, 0, jl, itim)
   GOTO 100

END SUBROUTINE zofset
