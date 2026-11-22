!     BMPRAC module common

!     + + + PARAMETERS + + +
INCLUDE 'PHCAT.INC'

COMMON/scrtch/bmpid, bmptyp, ncons, ngqual, ncats, nacid, pflag, bflag, &
   pivl, bivl, pyrend, byrend, bmppfg, bmpbfg, messu, msgfl, &
   bmpno, duma, uunits, iunits, ounits, punit, bunit, nday, &
   delt, ndays, hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, &
   ebyrfg, yr, mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, &
   nxtmon, spafp, spaknd, spivl, spopno, spout, spnund, &
   hyif, ivolfp, rcvolx, hyifc, civlfp, rccvfp, volffg, &
   volfrm, volfrc, hyof, rovfp, hyofc, crovfp, hyrf, rmvfp, &
   hyrfc, crmvfp, cnif, icnfp, rccnfp, conffg, confrm, &
   conid, cqtyid, confrc, cnof, rocnfp, cnrf, rmcnfp, htif, &
   ihtfp, rchtfp, htffg, htfrm, htfrc, htof, rohtfp, htrf, &
   rmhtfp, sdif, isedfp, rcsdfp, sedffg, sedfrm, sedfrc, &
   sdof, rosdfp, sdrf, rmsdfp, gqdif, idqfp, rcdqfp, gqsif, &
   isqfp, rcsqfp, gqffg, gqdfrm, gqsfrm, gqid, gqtyid, &
   gqdfrc, gqsfrc, gqdof, rodqfp, gqsof, rosqfp, gqdrf, &
   rmdqfp, gqsrf, rmsqfp, oxif, ioxfp, rcoxfp, oxffg, oxfrm, &
   oxfrc, oxof, rooxfp, oxrf, rmoxfp, dnuif, idnutx, rcdnux, &
   snuif, isnutx, rcsnux, nutffg, dnufrm, snufrm, dnufrc, &
   snufrc, dnuof, rodnux, snuof, rosnux, dnurf, rmdnux
COMMON/scrtch/snurf, rmsnux, pkif, iplkfp, rcpkfp, plkffg, plkfrm, &
   plkfrc, pkof, roplkx, pkrf, rmplkx, phif, iphfp, rcphfp, &
   phffg, phfrm, phfrc, phof, rophfp, phrf, rmphfp, acif, &
   iacidx, rcacix, aciffg, acifrm, acifrc, acof, roacix, acrf, rmacix, dumbmp
INTEGER :: bmpid(5), bmptyp, ncons, ngqual, ncats, nacid, &
           pflag(10), bflag(10), pivl, bivl, pyrend, byrend, &
           bmppfg, bmpbfg, messu, msgfl, bmpno, duma(2), uunits, &
           iunits, ounits, punit(2), bunit(2), nday(12), ndays, &
           hrfg, dayfg, stfg, edayfg, emonfg, epyrfg, ebyrfg, yr, &
           mon, day, hr, MIN, ivl, ivl1, pivlno, bivlno, nxtmon, &
           spafp, spaknd, spivl, spopno, spout, spnund, ivolfp, &
           rcvolx, civlfp(mxcat), rccvfp(mxcat), volffg, rovfp, &
           crovfp(mxcat), rmvfp, crmvfp(mxcat), icnfp(10), &
           rccnfp(10), conffg(10), rocnfp(10), rmcnfp(10), ihtfp, &
           rchtfp, htffg, rohtfp, rmhtfp, isedfp(3), rcsdfp(3), &
           sedffg(3), rosdfp(3), rmsdfp(3), idqfp(3), rcdqfp(3), &
           isqfp(3, 3), rcsqfp(3, 3), gqffg(12), rodqfp(3), &
           rosqfp(3, 3), rmdqfp(3), rmsqfp(3, 3), ioxfp(2), &
           rcoxfp(2), oxffg(2), rooxfp(2), rmoxfp(2), idnutx(4), &
           rcdnux(4), isnutx(3, 2), rcsnux(3, 2), nutffg(10), &
           rodnux(4), rosnux(3, 2), rmdnux(4), rmsnux(3, 2), &
           iplkfp(5), rcpkfp(5), plkffg(5), roplkx(5), rmplkx(5)
INTEGER :: iphfp(2), rcphfp(2), phffg(2), rophfp(2), rmphfp(2), &
           iacidx(7), rcacix(7), aciffg(7), roacix(7), rmacix(7)
REAL :: delt, hyif(5), hyifc(mxcat, 5), volfrm(12), volfrc, &
        hyof(5), hyofc(mxcat, 5), hyrf(5), hyrfc(mxcat, 5), &
        cnif(10, 5), confrm(12, 10), conid(5, 10), cqtyid(2, 10), &
        confrc(10), cnof(10, 5), cnrf(10, 5), htif(5), &
        htfrm(12), htfrc, htof(5), htrf(5), sdif(3, 5), &
        sedfrm(12, 3), sedfrc(3), sdof(3, 5), sdrf(3, 5), &
        gqdif(3, 5), gqsif(3, 3, 5), gqdfrm(12, 3), &
        gqsfrm(12, 3, 3), gqid(5, 3), gqtyid(2, 3), gqdfrc(3), &
        gqsfrc(3, 3), gqdof(3, 5), gqsof(3, 3, 5), gqdrf(3, 5), &
        gqsrf(3, 3, 5), oxif(2, 5), oxfrm(12, 2), oxfrc(2), &
        oxof(2, 5), oxrf(2, 5), dnuif(4, 5), snuif(3, 2, 5), &
        dnufrm(12, 4), snufrm(12, 3, 2), dnufrc(4), snufrc(3, 2), &
        dnuof(4, 5), snuof(3, 2, 5), dnurf(4, 5), snurf(3, 2, 5), &
        pkif(5, 5), plkfrm(12, 5), plkfrc(5), pkof(5, 5), &
        pkrf(5, 5), phif(2, 5), phfrm(12, 2), phfrc(2), &
        phof(2, 5), phrf(2, 5), acif(7, 5), acifrm(12, 7), acifrc(7), acof(7, 5), acrf(7, 5)
INTEGER :: dumbmp(14175)

EQUIVALENCE(asvec, bmpid(1)), (UNIT, uunits), (timfg, hrfg), &
   (datim, yr), (ivol, hyif(1)), (civol, hyifc(1, 1)), &
   (rovol, hyof(1)), (crovol, hyofc(1, 1)), (rmvol, hyrf(1)), (crmvol, hyrfc(1, 1)), &
   (icon, cnif(1, 1)), (rocon, cnof(1, 1)), (rmcon, cnrf(1, 1)), (iheat, htif(1)), &
   (roheat, htof(1)), (rmheat, htrf(1)), (ised, sdif(1, 1)), (rosed, sdof(1, 1)), &
   (rmsed, sdrf(1, 1)), (idqal, gqdif(1, 1)), (isqal, gqsif(1, 1, 1)), (rodqal, gqdof(1, 1))
EQUIVALENCE(rosqal, gqsof(1, 1, 1)), (rmdqal, gqdrf(1, 1)), &
   (rmsqal, gqsrf(1, 1, 1)), (iox, oxif(1, 1)), (roox, oxof(1, 1)), (rmox, oxrf(1, 1)), &
   (idnut, dnuif(1, 1)), (isnut, snuif(1, 1, 1)), &
   (rodnut, dnuof(1, 1)), (rosnut, snuof(1, 1, 1)), &
   (rmdnut, dnurf(1, 1)), (rmsnut, snurf(1, 1, 1)), &
   (iplk, pkif(1, 1)), (roplk, pkof(1, 1)), (rmplk, pkrf(1, 1)), (iph, phif(1, 1)), &
   (roph, phof(1, 1)), (rmph, phrf(1, 1)), (iacid, acif(1, 1)), (roacid, acof(1, 1))
EQUIVALENCE(rmacid, acrf(1, 1))
INTEGER :: asvec(1), UNIT(7), timfg(6), datim(5)
REAL :: ivol, civol(mxcat), rovol, crovol(mxcat), rmvol, &
        crmvol(mxcat), icon(10), rocon(10), rmcon(10), iheat, &
        roheat, rmheat, ised(3), rosed(3), rmsed(3), idqal(3), &
        isqal(3, 3), rodqal(3), rosqal(3, 3), rmdqal(3), &
        rmsqal(3, 3), iox(2), roox(2), rmox(2), idnut(4), &
        isnut(3, 2), rodnut(4), rosnut(3, 2), rmdnut(4), &
        rmsnut(3, 2), iplk(5), roplk(5), rmplk(5), iph(2), &
        roph(2), rmph(2), iacid(7), roacid(7), rmacid(7)
