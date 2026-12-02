SUBROUTINE osup(Sdatim, Edatim, Runmin, Runwid)
   USE hspf_crintp_storage, ONLY: &
         exgtab => crinv1_exgtab, &
         grptab => crinv1_grptab, &
         ngrps => crinv1_ngrps, &
         nopns => crinv1_nopns, &
         nxgrps => crinv1_nxgrps, &
         opno => crinv1_opno, &
         opntab => crinv1_opntab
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


! SUBROUTINE putosu is unused by hspf90 and was moved to 'unused_by_hspf90/HIOOSUP.F90'
