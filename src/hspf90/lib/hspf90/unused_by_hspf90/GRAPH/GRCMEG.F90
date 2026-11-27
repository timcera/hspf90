!

SUBROUTINE gputvl(Ival, Rval, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(IN), DIMENSION(265) :: Ival
   REAL, INTENT(IN), DIMENSION(64) :: Rval
   CHARACTER(1), INTENT(IN), DIMENSION(1400) :: Cval
   !
   ! Local variable declarations
   !
   INTEGER :: chcntr, icntr, l120, l240, l4, l6, l80, rcntr
   EXTERNAL copyc, copyi, copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Places values passed in via input arrays into CPLTV and CPLTC
   !     common blocks.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IVAL   - array containing values for all integer variables in CPLOT
   !     RVAL   - array containing values for all real variables in CPLOT
   !     CVAL   - array containing values for all character variables in CPLOT

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   l6 = 6
   l80 = 80
   l120 = 120
   l240 = 240

   DEvcod = Ival(1)
   DEvtyp = Ival(2)
   FE = Ival(3)
   NCrv = Ival(4)
   NVar = Ival(5)

   CALL copyr(l4, Rval, PLmx)
   CALL copyr(l4, Rval(5), PLmn)
   CALL copyr(TSMAX, Rval(9), YMin)
   rcntr = 9 + TSMAX
   CALL copyr(TSMAX, Rval(rcntr), YMax)
   rcntr = rcntr + TSMAX

   CALL copyi(l4, Ival(6), TIcs)
   XType = Ival(10)
   YType(1) = Ival(11)
   YType(2) = Ival(12)
   CALL copyi(TSMAX, Ival(13), WHich)
   icntr = 13 + TSMAX
   CALL copyi(3 * TSMAX, Ival(icntr), WChvr)
   icntr = icntr + 3 * TSMAX
   CALL copyi(TSMAX, Ival(icntr), CType)
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, Ival(icntr), DType)
   icntr = icntr + TSMAX

   CALL copyc(l240, Cval, TItl)
   CALL copyc(l80, Cval(241), YLabl)
   CALL copyc(l80, Cval(321), YXlabl)
   CALL copyc(l80, Cval(401), XLabl)
   CALL copyc(l80, Cval(481), YAlabl)
   CALL copyc(20 * TSMAX, Cval(561), LBv)
   chcntr = 561 + 20 * TSMAX
   CALL copyc(20 * TSMAX, Cval(chcntr), LBc)
   chcntr = chcntr + 20 * TSMAX

   CALL copyi(TSMAX, Ival(icntr), TStep)
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, Ival(icntr), TUnits)
   icntr = icntr + TSMAX
   CALL copyi(l6, Ival(icntr), SDatim)
   icntr = icntr + 6
   CALL copyi(l6, Ival(icntr), EDatim)
   icntr = icntr + 6
   CALL copyi(TSMAX, Ival(icntr), SYmbl)
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, Ival(icntr), LNtyp)
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, Ival(icntr), PAttrn)
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, Ival(icntr), COlor)
   icntr = icntr + TSMAX

   YLen = Rval(rcntr)
   XLen = Rval(rcntr + 1)
   ALen = Rval(rcntr + 2)
   YPage = Rval(rcntr + 3)
   XPage = Rval(rcntr + 4)
   XPhys = Rval(rcntr + 5)
   YPhys = Rval(rcntr + 6)
   SIzel = Rval(rcntr + 7)
   LOclgd(1) = Rval(rcntr + 8)
   LOclgd(2) = Rval(rcntr + 9)
   rcntr = rcntr + 10

   CALL copyi(TSMAX, Ival(icntr), TRansf)
   icntr = icntr + TSMAX

   BValfg(1) = Ival(icntr)
   BValfg(2) = Ival(icntr + 1)
   BValfg(3) = Ival(icntr + 2)
   BValfg(4) = Ival(icntr + 3)
   icntr = icntr + 4

   BLnkit(1) = Rval(rcntr)
   BLnkit(2) = Rval(rcntr + 1)
   BLnkit(3) = Rval(rcntr + 2)
   BLnkit(4) = Rval(rcntr + 3)
   rcntr = rcntr + 4

   CALL copyc(l120, Cval(chcntr), CTxt)

   CPr = Ival(icntr)
   NChr = Ival(icntr + 1)
   MTplut = Ival(icntr + 2)

   FYt = Rval(rcntr)
   FXt = Rval(rcntr + 1)
   CALL copyr(l4, Rval(rcntr + 2), XWinlc)

END SUBROUTINE gputvl


SUBROUTINE ggetvl(Ival, Rval, Cval)
   IMPLICIT NONE(TYPE, EXTERNAL)
   INCLUDE 'PTSMAX.INC'
   INCLUDE 'CPLOT.INC'
   !
   ! Dummy argument declarations
   !
   INTEGER, INTENT(OUT), DIMENSION(265) :: Ival
   REAL, INTENT(OUT), DIMENSION(64) :: Rval
   CHARACTER(1), INTENT(OUT), DIMENSION(1400) :: Cval
   !
   ! Local variable declarations
   !
   INTEGER :: chcntr, icntr, l120, l240, l4, l6, l80, rcntr
   EXTERNAL copyc, copyi, copyr
   !
   ! End of declarations
   !

   !     + + + PURPOSE + + +
   !     Places values from CPLTV and CPLTC common blocks in output arrays.

   !     + + + DUMMY ARGUMENTS + + +

   !     + + + ARGUMENT DEFINITIONS + + +
   !     IVAL   - array containing values for all integer variables in CPLOT
   !     RVAL   - array containing values for all real variables in CPLOT
   !     CVAL   - array containing values for all character variables in CPLOT

   !     + + + PARAMETERS + + +

   !     + + + COMMON BLOCKS + + +

   !     + + + LOCAL VARIABLES + + +

   !     + + + EXTERNALS + + +

   !     + + + END SPECIFICATIONS + + +

   l4 = 4
   l6 = 6
   l80 = 80
   l120 = 120
   l240 = 240

   Ival(1) = DEvcod
   Ival(2) = DEvtyp
   Ival(3) = FE
   Ival(4) = NCrv
   Ival(5) = NVar

   CALL copyr(l4, PLmx, Rval)
   CALL copyr(l4, PLmn, Rval(5))
   CALL copyr(TSMAX, YMin, Rval(9))
   rcntr = 9 + TSMAX
   CALL copyr(TSMAX, YMax, Rval(rcntr))
   rcntr = rcntr + TSMAX

   CALL copyi(l4, TIcs, Ival(6))
   Ival(10) = XType
   Ival(11) = YType(1)
   YType(2) = Ival(12)
   CALL copyi(TSMAX, WHich, Ival(13))
   icntr = 13 + TSMAX
   CALL copyi(3 * TSMAX, WChvr, Ival(icntr))
   icntr = icntr + 3 * TSMAX
   CALL copyi(TSMAX, CType, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, DType, Ival(icntr))
   icntr = icntr + TSMAX

   CALL copyc(l240, TItl, Cval)
   CALL copyc(l80, YLabl, Cval(241))
   CALL copyc(l80, YXlabl, Cval(321))
   CALL copyc(l80, XLabl, Cval(401))
   CALL copyc(l80, YAlabl, Cval(481))
   CALL copyc(20 * TSMAX, LBv, Cval(561))
   chcntr = 561 + 20 * TSMAX
   CALL copyc(20 * TSMAX, LBc, Cval(chcntr))
   chcntr = chcntr + 20 * TSMAX

   CALL copyi(TSMAX, TStep, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, TUnits, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(l6, SDatim, Ival(icntr))
   icntr = icntr + 6
   CALL copyi(l6, EDatim, Ival(icntr))
   icntr = icntr + 6
   CALL copyi(TSMAX, SYmbl, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, LNtyp, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, PAttrn, Ival(icntr))
   icntr = icntr + TSMAX
   CALL copyi(TSMAX, COlor, Ival(icntr))
   icntr = icntr + TSMAX

   Rval(rcntr) = YLen
   Rval(rcntr + 1) = XLen
   Rval(rcntr + 2) = ALen
   Rval(rcntr + 3) = YPage
   Rval(rcntr + 4) = XPage
   Rval(rcntr + 5) = XPhys
   Rval(rcntr + 6) = YPhys
   Rval(rcntr + 7) = SIzel
   Rval(rcntr + 8) = LOclgd(1)
   Rval(rcntr + 9) = LOclgd(2)
   rcntr = rcntr + 10

   CALL copyi(TSMAX, TRansf, Ival(icntr))
   icntr = icntr + TSMAX

   Ival(icntr) = BValfg(1)
   Ival(icntr + 1) = BValfg(2)
   Ival(icntr + 2) = BValfg(3)
   Ival(icntr + 3) = BValfg(4)
   icntr = icntr + 4

   Rval(rcntr) = BLnkit(1)
   Rval(rcntr + 1) = BLnkit(2)
   Rval(rcntr + 2) = BLnkit(3)
   Rval(rcntr + 3) = BLnkit(4)
   rcntr = rcntr + 4

   CALL copyc(l120, CTxt, Cval(chcntr))

   Ival(icntr) = CPr
   Ival(icntr + 1) = NChr
   Ival(icntr + 2) = MTplut

   Rval(rcntr) = FYt
   Rval(rcntr + 1) = FXt
   CALL copyr(l4, XWinlc, Rval(rcntr + 2))

END SUBROUTINE ggetvl
