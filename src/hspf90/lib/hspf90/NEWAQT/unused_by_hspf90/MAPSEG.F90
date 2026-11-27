!

SUBROUTINE mapseg(Messfl, Sclu, Wdmpfl, Dpldsn)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PMXSEG.INC'
   INCLUDE 'PMXANI.INC'
   INCLUDE 'CMPSEG.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN) :: Messfl
   INTEGER, INTENT(IN) :: Sclu
   INTEGER, INTENT(IN) :: Wdmpfl
   INTEGER, INTENT(IN) :: Dpldsn
   !
   ! Local variable declarations
   !
   INTEGER :: act, actset, clr, donfg, dtag, dtts, dttu, errcod, i, i0, i1, i4, i6, iclr, ifil, &
         & init, isty, j, len, lincnt, movie, nvals, qflag, retcod, sgrp
   CHARACTER(1), DIMENSION(1) :: blnk
   CHARACTER(8) :: cdsid
   INTEGER, DIMENSION(6) :: curdat, ledate, lsdate, newdat
   CHARACTER(1), DIMENSION(21) :: dstrng
   INTEGER(KIND=INT16) :: int2
   INTEGER, DIMENSION(2) :: lsedat, lssdat
   REAL :: perdon, r0, wid
   REAL, DIMENSION(MXSEG) :: prewid
   REAL, DIMENSION(1) :: rval
   CHARACTER(1), DIMENSION(78) :: strin1
   EXTERNAL c1int, chrchr, copyi, datlst, decchr, dtact, dtget, gemadr, gslwsc, paumen, pmxcnw, &
         & prntxt, timadd, timdif, tsbget, tsbtim, tsbwds, zbldwr, zipc, zipr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display line segments on a map in specified colors

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number
   !     WDMPFL - unit number of wdm boundary file (with dlgs)
   !     DPLDSN - dataset number to display

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + INTRINSICS + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   IF (CUrani > 0) THEN
      !       an animation set is current, continue
      i0 = 0
      i1 = 1
      i4 = 4
      i6 = 6
      iclr = 0
      ifil = 0
      isty = 0
      !       look through all map segment specs to see if we want movie
      movie = 0
      DO i = 1, NSeg(CUrani)
         !           assume we want movie
         IF (DSn(CUrani, i)/=0) movie = 1
      END DO
      CALL dtact(actset)
      !         no active date set, cant do movie
      IF (actset < 1) movie = 0
      IF (movie == 0) THEN
         !         dont want movie, just draw segments once
         DO i = 1, NSeg(CUrani)
            clr = CLr1(CUrani, i)
            !           set line width scale factor
            CALL gslwsc(WId1(CUrani, i))
            CALL gemadr(Wdmpfl, Dpldsn, ATmaj(CUrani, i), ATmin(CUrani, i), clr, iclr, ifil, isty)
         END DO
      ELSE
         !         show time! get current time set specs
         CALL dtget(actset, act, cdsid, lsdate, ledate, lssdat, lsedat, dttu, dtts, dtag)
         CALL timdif(lsdate, ledate, dttu, dtts, nvals)
         CALL copyi(i6, lsdate, curdat)
         perdon = 100.0 / float(nvals)
         len = 78
         blnk(1) = " "
         CALL zipc(len, blnk(1), strin1)
         IF (nvals > 0) THEN
            !           set time unit parameters
            qflag = 31
            CALL tsbtim(dttu, dtts, dtag, qflag)
            sgrp = 69
            !           display current date in window, percent complete
            CALL pmxcnw(Messfl, Sclu, sgrp, i6, i1, i1, lincnt)
            CALL datlst(curdat, dstrng, len, errcod)
            CALL chrchr(len, dstrng, strin1(3))
            CALL decchr(perdon, i4, i1, len, strin1(45))
            len = 78
            CALL zbldwr(len, strin1, i0, i1, donfg)

            r0 = 0.0
            CALL zipr(NSeg(CUrani), r0, prewid)
            j = 0
            init = -1
            Loop_1_1: DO
               j = j + 1
               !             loop through each time interval
               IF (init == 1) THEN
                  !               need to initialize screen again
                  sgrp = 69
                  CALL pmxcnw(Messfl, Sclu, sgrp, i6, i1, i1, lincnt)
                  init = 0
               END IF
               perdon = 100.0 * float(j) / float(nvals)
               len = 78
               CALL zipc(len, blnk(1), strin1)
               CALL datlst(curdat, dstrng, len, errcod)
               CALL chrchr(len, dstrng, strin1(3))
               CALL decchr(perdon, i4, i1, len, strin1(45))
               len = 78
               CALL zbldwr(len, strin1, init, i1, donfg)
               !               overwrite last record from now on
               IF (init == 0) init = -1
               DO i = 1, NSeg(CUrani)
                  !               for each segment, get data at this time
                  IF (ATmaj(CUrani, i)/=0 .OR. ATmin(CUrani, i)/=0) THEN
                     !                 want to draw something for this set of specs
                     IF (DSn(CUrani, i) == 0) THEN
                        !                   no data set number specified, use first spec
                        clr = CLr1(CUrani, i)
                        wid = WId1(CUrani, i)
                     ELSE
                        CALL tsbwds(FIlunt, DSn(CUrani, i))
                        CALL tsbget(curdat, i1, rval(1), retcod)
                        IF (retcod/=0) THEN
                           !                     problem getting value
                           clr = 0
                           WRITE(99, *) "problem getting value in mapseg"
                           !                     now that we have this value, which class is it in
                        ELSE IF (rval(1) > RMax(CUrani, i)) THEN
                           !                       class 3
                           clr = CLr3(CUrani, i)
                           wid = WId3(CUrani, i)
                        ELSE IF (rval(1) >= RMin(CUrani, i) .AND. rval(1) <= RMax(CUrani, i)) THEN
                           !                       class 2
                           clr = CLr2(CUrani, i)
                           wid = WId2(CUrani, i)
                        ELSE
                           !                       class 1
                           clr = CLr1(CUrani, i)
                           wid = WId1(CUrani, i)
                        END IF
                     END IF
                     IF (prewid(i) > wid) THEN
                        !                   previous width was greater than this, blank it
                        CALL gslwsc(prewid(i))
                        CALL gemadr(Wdmpfl, Dpldsn, ATmaj(CUrani, i), ATmin(CUrani, i), i0, iclr, &
                              & ifil, isty)
                     END IF
                     !                 set line width scale factor
                     CALL gslwsc(wid)
                     prewid(i) = wid
                     !                 draw each segment at this time
                     CALL gemadr(Wdmpfl, Dpldsn, ATmaj(CUrani, i), ATmin(CUrani, i), clr, iclr, &
                           & ifil, isty)
                  END IF
               END DO
               !               didnt just single step, check for pause key
               IF (int2/=-2) CALL c1int(int2)
               IF (int2 == 32 .OR. int2 == -2) THEN
                  !               rewrite current date
                  len = 78
                  CALL zbldwr(len, strin1, init, init, donfg)
                  !               write blank line
                  CALL zbldwr(i1, blnk, i0, init, donfg)
                  !               do pause menu
                  CALL paumen(Messfl, Sclu, int2)
                  init = 1
               ELSE IF (int2/=-1) THEN
                  !               other character (besides pause or single step), ignore
                  WRITE(99, *) "other character ", int2
                  int2 = -1
               END IF
               !             get date for next time step
               CALL timadd(curdat, dttu, dtts, i1, newdat)
               CALL copyi(i6, newdat, curdat)
               IF (.NOT.(j < nvals .AND. (int2 == -1 .OR. int2 == -2))) EXIT Loop_1_1
            END DO Loop_1_1
         END IF
      END IF
      !       set line width scale factor back to original
      rval(1) = 1.0
      CALL gslwsc(rval(1))
   ELSE
      !       no current set of map animation specifications
      sgrp = 72
      CALL prntxt(Messfl, Sclu, sgrp)
   END IF

END SUBROUTINE mapseg


SUBROUTINE paumen(Messfl, Sclu, Int2)
   USE, INTRINSIC :: iso_fortran_env, ONLY: &
         INT16
   IMPLICIT NONE(TYPE, EXTERNAL)
   !
   ! Dummy argument declarations
   !
   INTEGER :: Messfl
   INTEGER :: Sclu
   INTEGER(KIND=INT16), INTENT(OUT) :: Int2
   !
   ! Local variable declarations
   !
   INTEGER :: resp, sgrp
   EXTERNAL qresp, zmnsst
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     display map animation pause menu

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINTIONS + + +
   !     MESSFL - message file unit number
   !     SCLU   - cluster number
   !     INT2   - return code from pause check

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   !     keep date on screen before menu
   CALL zmnsst
   sgrp = 70
   resp = 1
   CALL qresp(Messfl, Sclu, sgrp, resp)

   IF (resp == 1) THEN
      !       user wanted to pause but now resume
      Int2 = -1
   ELSE IF (resp == 2) THEN
      !       user wants to single step
      Int2 = -2
   ELSE IF (resp == 3) THEN
      !       user wants to quit
      Int2 = 0
   END IF

END SUBROUTINE paumen
