SUBROUTINE osup(Sdatim, Edatim, Runmin, Runwid)
   USE hspf_crintp_v1
   USE hspf_osup_state, ONLY: &
         osupm
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write the operations supervisor instruction file - osupfl

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN), DIMENSION(5) :: Sdatim
   INTEGER, INTENT(IN), DIMENSION(5) :: Edatim
   INTEGER, INTENT(IN) :: Runmin
   INTEGER, INTENT(IN) :: Runwid

   !  + + + ARGUMENT DEFINITIONS + + +
   !     SDATIM - starting date/time
   !     EDATIM - ending date/time
   !     RUNMIN - ???
   !     RUNWID - ???

   !  + + + COMMON BLOCKS + + +
   !     + + + COMMON BLOCKS- INTERP1 + + +

   !  + + + SAVES + + +
   INTEGER, DIMENSION(7), SAVE :: dumos1
   INTEGER, DIMENSION(2), SAVE :: dumos2
   INTEGER, DIMENSION(3), SAVE :: dumos3

   !  + + + LOCAL VARIABLES + + +
   INTEGER :: delt, extwid, exupfg, grp, grpnd, grpst, i, idummy, inspan, lspan, nx, okey, omcode, &
         & opnd, opst, optno, osvknd, osvkst, repeat, replst, tsgknd, tsgkst, tspknd, tspkst, &
         & wid, width, wlast, xdelt, xrepet, xspan, xwidth

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +
   DATA dumos1, dumos2, dumos3/12*0/

   !  + + + EXTERNALS + + +
   EXTERNAL hspf_ini

   !     + + + HISTORY + + +
   !     2002  THJ allowed external control and interaction for IHM
   !     2005  PBD enhanced external control capability to allow external width > width

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   okey = 1

   !     general run information
   OSupm(1, okey) = NXgrps
   DO i = 1, 5
      OSupm(i + 1, okey) = Sdatim(i)
      OSupm(i + 6, okey) = Edatim(i)
   END DO

   !     exgroup loop
   DO nx = 1, NXgrps
      !       because expad is not implemented in this release of hspf,
      !       we assign dummy values to its properties.
      xrepet = 1
      xwidth = 0
      xdelt = 0
      xspan = Runmin
      grpst = EXgtab(1, nx)
      grpnd = EXgtab(2, nx)
      NGrps = grpnd - grpst + 1
      okey = okey + 1
      OSupm(1, okey) = xrepet
      OSupm(2, okey) = xwidth
      OSupm(3, okey) = xdelt
      OSupm(4, okey) = NGrps
      DO i = 1, 7
         OSupm(i + 4, okey) = dumos1(i)
      END DO

      !       ingroup loop
      DO grp = grpst, grpnd
         delt = GRptab(3, grp)
         wid = GRptab(5, grp)
         opst = GRptab(1, grp)
         opnd = GRptab(2, grp)
         NOpns = opnd - opst + 1

         !         initialize width restriction due to external operations
         CALL hspf_ini(delt, opst, opnd, OPntab, exupfg, extwid)
         IF (extwid == 0) THEN
            !           no external restriction
            width = wid
            !           change inspan to external restriction
         ELSE IF (extwid < wid) THEN
            width = extwid
         ELSE
            !             don't use an external restriction
            width = wid
         END IF
         inspan = delt * width

         !         find out how many inspans there are in an exspan
         idummy = xspan / inspan
         lspan = xspan - (idummy * inspan)
         IF (lspan == 0) THEN
            !           last inspan is complete
            wlast = width
            repeat = idummy
         ELSE
            !           last inspan is incomplete
            wlast = lspan / delt
            repeat = idummy + 1
         END IF

         replst = repeat
         okey = okey + 1
         OSupm(1, okey) = repeat
         OSupm(2, okey) = replst
         OSupm(3, okey) = width
         OSupm(4, okey) = wlast
         OSupm(5, okey) = delt
         OSupm(6, okey) = NOpns
         OSupm(7, okey) = Runwid
         OSupm(8, okey) = exupfg
         OSupm(9, okey) = extwid
         DO i = 1, 2
            OSupm(i + 9, okey) = dumos2(i)
         END DO

         !         operation loop
         DO OPno = opst, opnd
            omcode = OPntab(4, OPno)
            optno = OPntab(3, OPno)
            tsgkst = OPntab(17, OPno)
            tsgknd = OPntab(18, OPno)
            tspkst = OPntab(19, OPno)
            tspknd = OPntab(20, OPno)
            osvkst = OPntab(7, OPno)
            osvknd = OPntab(8, OPno)

            okey = okey + 1
            OSupm(1, okey) = omcode
            OSupm(2, okey) = optno
            OSupm(3, okey) = tsgkst
            OSupm(4, okey) = tsgknd
            OSupm(5, okey) = tspkst
            OSupm(6, okey) = tspknd
            OSupm(7, okey) = osvkst
            OSupm(8, okey) = osvknd
            DO i = 1, 3
               OSupm(i + 8, okey) = dumos3(i)
            END DO

         END DO

      END DO

   END DO

END SUBROUTINE osup


SUBROUTINE putosu(Key, Osubf1, Osubf2, Osubf3, Osubf4, Osubf5, Osubf6, Osubf7, Osubf8, Osubf9, &
      & Osub10, Osub11)
   USE hspf_osup_state, ONLY: &
         osupm
   IMPLICIT NONE(TYPE, EXTERNAL)

   !  + + + PURPOSE + + +
   !     Write an OSUP line

   !  + + + DUMMY ARGUMENTS + + +
   INTEGER, INTENT(IN) :: Key
   INTEGER, INTENT(IN) :: Osubf1
   INTEGER, INTENT(IN) :: Osubf2
   INTEGER, INTENT(IN) :: Osubf3
   INTEGER, INTENT(IN) :: Osubf4
   INTEGER, INTENT(IN) :: Osubf5
   INTEGER, INTENT(IN) :: Osubf6
   INTEGER, INTENT(IN) :: Osubf7
   INTEGER, INTENT(IN) :: Osubf8
   INTEGER, INTENT(IN) :: Osubf9
   INTEGER, INTENT(IN) :: Osub10
   INTEGER, INTENT(IN) :: Osub11

   !  + + + ARGUMENT DEFINITIONS + + +
   !     KEY    - record number
   !     OSUBF1 - ???
   !     OSUBF2 - ???
   !     OSUBF3 - ???
   !     OSUBF4 - ???
   !     OSUBF5 - ???
   !     OSUBF6 - ???
   !     OSUBF7 - ???
   !     OSUBF8 - ???
   !     OSUBF9 - ???
   !     OSUB10 - ???
   !     OSUB11 - ???

   !  + + + COMMON BLOCKS + + +

   !  + + + SAVES + + +

   !  + + + LOCAL VARIABLES + + +

   !  + + + FUNCTIONS + + +

   !  + + + INTRINSICS + + +

   !  + + + DATA INITIALIZATIONS + + +

   !  + + + EXTERNALS + + +

   !  + + + STATEMENT INCLUDES + + +

   !  + + + END SPECIFICATIONS + + +

   OSupm(1, Key) = Osubf1
   OSupm(2, Key) = Osubf2
   OSupm(3, Key) = Osubf3
   OSupm(4, Key) = Osubf4
   OSupm(5, Key) = Osubf5
   OSupm(6, Key) = Osubf6
   OSupm(7, Key) = Osubf7
   OSupm(8, Key) = Osubf8
   OSupm(9, Key) = Osubf9
   OSupm(10, Key) = Osub10
   OSupm(11, Key) = Osub11

END SUBROUTINE putosu
