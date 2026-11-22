PROGRAM SPACE

   ! Code converted using TO_F90 by Alan Miller
   ! Date: 2025-08-10  Time: 02:01:35

   IMPLICIT NONE
   INTEGER :: messfl, wdmsfl, ronwfg, retcod, dsn, dsntyp, i
   INTEGER :: stdate(6), ndim, numn(3), basn(3), skpn(3), nval
   INTEGER :: lrec, grpcnt, dimx, dimy, dimz, dimdat, dtype
   INTEGER :: delt, dtovwr, qualfg, tunits
   REAL :: rbuff(10000)
   CHARACTER(LEN=64) :: msname, wdname

   EXTERNAL wdbopn, wdlbax, wdflcl
   DATA stdate/2001, 1, 1, 0, 0, 0/

   CALL wdbfin
   DO i = 1, 10000
      rbuff(i) = FLOAT(i)
   END DO

   messfl = 9
   msname = "message.wdm"
   ronwfg = 1
   CALL wdbopn(messfl, msname, ronwfg, retcod)
   WRITE(*, *) "opened ", msname, retcod

   wdmsfl = 10
   wdname = "space.wdm"
   ronwfg = 2
   CALL wdbopn(wdmsfl, wdname, ronwfg, retcod)
   WRITE(*, *) "opened ", wdname, retcod

   !     write (*,*) 'building dsn 1 as timeseries'
   !     dsn= 1
   !     dsntyp= 1
   !     call mkdsn(wdmsfl,dsn,dsntyp,messfl,
   !    o           retcod)
   !     write (*,*) 'made dsn 1:retcod',retcod
   !     if (retcod .eq. 0) then
   !       delt= 1
   !       dtovwr= 1
   !       qualfg= 0
   !       tunits= 4
   !       nval= 8000
   !       call wdtput(wdmsfl,dsn,delt,stdate,nval,dtovwr,qualfg,tunits,
   !    i              rbuff,
   !    o              retcod)
   !       write (*,*) 'wrote 1000',retcod
   !     end if

   WRITE(*, *) "building dsn 101 as spacetime"
   dsn = 101
   dsntyp = 7
   CALL mkdsn(wdmsfl, dsn, dsntyp, messfl, retcod)
   WRITE(*, *) "mkdsn retcod", retcod
   IF (retcod == 0) THEN
      ndim = 3
      numn(1) = 10
      numn(2) = 20
      numn(3) = 5
      basn(1) = 1
      basn(2) = 1
      basn(3) = 1
      skpn(1) = 0
      skpn(2) = 0
      skpn(3) = 0
      nval = 8000
      CALL wstptr(wdmsfl, dsn, stdate, ndim, numn, basn, skpn, nval, rbuff, &
            retcod)
      WRITE(*, *) "wrote nval", nval, retcod
   END IF

   CALL wdflcl(wdmsfl, retcod)
   CALL wdflcl(messfl, retcod)
END PROGRAM SPACE


SUBROUTINE mkdsn(wdmsfl, dsn, dsntyp, messfl, retcod)
   USE iso_fortran_env, ONLY: INT32
   IMPLICIT NONE

   INTEGER, INTENT(INOUT) :: wdmsfl
   INTEGER, INTENT(INOUT) :: dsn
   INTEGER, INTENT(INOUT) :: dsntyp
   INTEGER, INTENT(INOUT) :: messfl
   INTEGER, INTENT(INOUT) :: retcod

   INTEGER :: lrec, grpcnt, lind, pdat, pdatv, psa
   INTEGER :: dimx, dimy, dimz, dimdat, dtype
   INTEGER :: ind, ilen, saval(1)
   CHARACTER(LEN=1) :: savac(4)

   EXTERNAL wdrcgo
   INTEGER :: wdrcgo

   INCLUDE 'CFBUFF.INC'

   !     call wdbcrl(wdmsfl,dsn,dsntyp,
   !    o            retcod)
   CALL wdlbad(wdmsfl, dsn, dsntyp, psa)
   WRITE(*, *) "made dsn,psa", dsn, psa

   IF (dsntyp == 7) THEN
      !       set dimensions
      ind = 266
      ilen = 1
      saval(1) = 10
      CALL wdbsai(wdmsfl, dsn, messfl, ind, ilen, saval, retcod)
      WRITE(*, *) "added dimx", saval(1), retcod
      ind = 267
      ilen = 1
      saval(1) = 20
      CALL wdbsai(wdmsfl, dsn, messfl, ind, ilen, saval, retcod)
      WRITE(*, *) "added dimy", saval(1), retcod
      ind = 268
      ilen = 1
      saval(1) = 5
      CALL wdbsai(wdmsfl, dsn, messfl, ind, ilen, saval, retcod)
      WRITE(*, *) "added dimz", saval(1), retcod
      ind = 265
      ilen = 4
      savac(1) = "R"
      savac(2) = "E"
      savac(3) = "A"
      savac(4) = "L"
      CALL wdbsac(wdmsfl, dsn, messfl, ind, ilen, savac, retcod)
      WRITE(*, *) "added data type:", savac, ":", retcod

      CALL wdschk(wdmsfl, dsn, dsntyp, lrec, grpcnt, retcod)
      WRITE(*, *) "lrec,grpcnt,retcod", lrec, grpcnt, retcod
      !       if (retcod .eq. 0) then
      !         lind= wdrcgo(wdmsfl,lrec)
      !         write (*,*) 'lind',lind
      !         if (lind .gt. 0) then
      !           pdat= wibuff(11,lind)
      !           pdatv= wibuff(12,lind)
      !           write(*,*)'wdmsfl,dsn,lind,pdat,pdatv',
      !    $                 wdmsfl,dsn,lind,pdat,pdatv
      !         end if
      !       end if
   END IF

   IF (retcod == 0) THEN
      CALL wdschk(wdmsfl, dsn, dsntyp, lrec, grpcnt, retcod)
      WRITE(*, *) "checking dsn: lrec,grpcnt,retcod", lrec, grpcnt, retcod
      IF (retcod == 0) THEN
         lind = wdrcgo(wdmsfl, lrec)
         WRITE(*, *) "get record index", lind
         IF (lind <= 0) THEN
            !           retcod= 3
         ELSE
            IF (dsntyp == 7) THEN
               !             check dimensions
               CALL wstdim(wibuff(1, lind), dimx, dimy, dimz, dimdat, dtype)
               WRITE(*, *) "check dims,type", dimx, dimy, dimz, dimdat, dtype
            END IF
         END IF
      ELSE
         !         retcod= 2
      END IF
   ELSE
      !       retcod= 1
   END IF

   RETURN
END SUBROUTINE mkdsn
