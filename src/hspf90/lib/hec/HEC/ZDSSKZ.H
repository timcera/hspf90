!     ---------------------------------------

!     DSS main pointers common block

!     NBSIZE is the record length (buffer size) in 32 bit integer words
!     PARAMETER (NBSIZE=448)
INTEGER :: nbsize
parameter(nbsize=127)
!     PARAMETER (NBSIZE=512)
!     PARAMETER (NBSIZE=128)

common/zdsskz/knv, kunit, kmult, kperm, kdss, knrecs, kfsize, &
   khsize, klock, kdead, kvers, kcreat, klwdat, klwtim, ktags, &
   kreado, khash, ktable, kbnblk, kbnrem, kbnsiz, kafbin, kseqno, &
   kanbin, kfilew, kpnhea, kpndat, klpfou, kintab, kiqual, &
   kainfo, kdtype, klpatl, klpath, kbstat, kbnpat, &
   kbpath, kbainf, kbnhea, kbndat, kbtype, kblnda, &
   kbtag, kbres1, kiflag, kicomp, kmxrec, kbsadd, &
   kistat, kinpat, kipath, kipass, kmxprt, kires, kiadat, kilnda, &
   kindat, kitype, kiver, kiprog, kidate, kitime, kitag, &
   kiaihe, kinihe, kiache, kinche, kiauhe, kinuhe, &
   kiprec, kpadd, kpjbin, key1, key2, key3, kbhash, ktagbk, &
   kbins, khused, kbover, kmaxph, kmaxhc, krbnpa, krbhbe, krbhen, &
   krbdbe, krbden, krbpat, kwbnpa, kwbsiz, kwbhad, kwbdad, &
   kwbpat, kcompi, kcompn, kcomp, khandl, kfiles, kname, &
   kitsin, kitsda, kitsmo, kitsye, kitsde, kitsce, kwlock, kexcl, ksuser, kfpass

INTEGER :: knv, kunit, kmult, kperm, kdss, knrecs, kfsize, &
           khsize, klock, kdead, kvers, kcreat, klwdat, klwtim, ktags, &
           kreado, khash, ktable, kbnblk, kbnrem, kbnsiz, kafbin, kseqno, &
           kanbin, kfilew, kpnhea, kpndat, klpfou, kintab, kiqual, &
           kainfo, kdtype, klpatl, klpath, kbstat, kbnpat, &
           kbpath, kbainf, kbnhea, kbndat, kbtype, kblnda, &
           kbtag, kbres1, kiflag, kicomp, kmxrec, kbsadd, &
           kistat, kinpat, kipath, kipass, kmxprt, kires, kiadat, kilnda, &
           kindat, kitype, kiver, kiprog, kidate, kitime, kitag, &
           kiaihe, kinihe, kiache, kinche, kiauhe, kinuhe, &
           kiprec, kpadd, kpjbin, key1, key2, key3, kbhash, ktagbk, &
           kbins, khused, kbover, kmaxph, kmaxhc, krbnpa, krbhbe, krbhen, &
           krbdbe, krbden, krbpat, kwbnpa, kwbsiz, kwbhad, kwbdad, &
           kwbpat, kcompi, kcompn, kcomp, khandl, kfiles, kname, &
           kitsin, kitsda, kitsmo, kitsye, kitsde, kitsce, kwlock, kexcl, ksuser, kfpass

!     ---------------------------------------
