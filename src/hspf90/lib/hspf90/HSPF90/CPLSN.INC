!     PERLND module common
!            SNOW section
COMMON/scrtch/airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
   mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag, &
   bflag, pivl, bivl, pyrend, byrend, perpfg, perbfg, &
   uunits, iunits, ounits, punit, bunit, messu, msgfl, lsno, &
   lsid, delt, delt60, delt5, nday, ndays, dumw, hrfg, dayfg, &
   stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, hr, &
   MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
   spivl, spopno, spout, spnund, dumgen, dum1, precfp, dum2, &
   airtmp, dum3, airtfp, snif, dtmpg, winmov, solrad, dtgfp, &
   winmfp, solrfp, ccfp, icefg, snopfg, vkmfg, svp, lat, &
   melev, shade, snowcf, covind, kmelt, tbase, rdcsn, tsnow, &
   snoevp, ccfact, mwater, mgmelt, kmeltm, dryfg, iregfg, &
   snoffg, rainfg, hr6fg, snwcnt, snecnt, packf, packw, &
   packi, pdepth, covinx, neghts, xlnmlt, rdenpf, skyclr, &
   snocov, dull, albedo, paktmp, dewtmp, snotmp, snst4, &
   rdnsn, mneghs, packwc, neght, gmeltr, compct, snowep, &
   mostht, vap, packfp, pffp, pwfp, pifp, pdepfp, covxfp, &
   nhtsfp, xlnmfp, rdpffp, skycfp, snocfp, dullfp, albfp, &
   paktfp, dewtfp, snotfp, sncf1, sncf2, rainf, snffp
COMMON/scrtch/prnfp, snefp, wyfp, meltfp, rnffp, dumper
INTEGER :: airtfg, snowfg, pwatfg, sedfg, pstfg, pwgfg, pqalfg, &
           mstlfg, pestfg, nitrfg, phosfg, tracfg, agfg, pflag(12), &
           bflag(12), pivl, bivl, pyrend, byrend, perpfg, perbfg, &
           uunits, iunits, ounits, punit(2), bunit(2), messu, &
           msgfl, lsno, lsid(5), nday(12), ndays, dumw(2), hrfg, &
           dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, mon, day, &
           hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, spafp, spaknd, &
           spivl, spopno, spout, spnund, dumgen(13), precfp, &
           airtfp, dtgfp, winmfp, solrfp, ccfp, icefg, snopfg, &
           vkmfg, dryfg, iregfg, snoffg, rainfg, hr6fg, snwcnt(1), &
           snecnt(2), packfp, pffp, pwfp, pifp, pdepfp, covxfp, &
           nhtsfp, xlnmfp, rdpffp, skycfp, snocfp, dullfp, albfp, &
           paktfp, dewtfp, snotfp, snffp, prnfp, snefp, wyfp, meltfp, rnffp
REAL :: delt, delt60, delt5, airtmp, snif(5), dtmpg, winmov, &
        solrad, svp(40), lat, melev, shade, snowcf, covind, &
        kmelt, tbase, rdcsn, tsnow, snoevp, ccfact, mwater, &
        mgmelt, kmeltm(12), packf, packw, packi, pdepth, covinx, &
        neghts, xlnmlt, rdenpf, skyclr, snocov, dull, albedo, &
        paktmp, dewtmp, snotmp, snst4(5), rdnsn, mneghs, packwc, &
        neght, gmeltr, compct, snowep, mostht, vap, sncf1(5, 5), sncf2(2, 5), rainf
INTEGER :: dum1(3), dum2(25), dum3, dumper(17681)

EQUIVALENCE(asvec, airtfg), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (prec, snif), (snpm1, lat), (snpm2, rdcsn), &
   (snst1, packf), (snst2, rdenpf), (snst3, paktmp), &
   (pack, snst4), (snowf, sncf1(1, 1)), (prain, sncf1(2, 1)), (snowe, sncf1(3, 1)), &
   (wyield, sncf1(4, 1)), (melt, sncf1(5, 1)), (pakin, sncf2(1, 1)), (pakdif, sncf2(2, 1))
INTEGER :: asvec(12), UNIT(7), timfg(6), datim(5)
REAL :: prec, snpm1(7), snpm2(6), snst1(7), snst2(5), snst3(3), &
        pack, snowf, prain, snowe, wyield, melt, pakin, pakdif
