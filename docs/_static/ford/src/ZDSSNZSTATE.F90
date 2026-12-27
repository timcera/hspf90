MODULE hec_zdssnz_state
   USE hec_word_state, ONLY: ncmw, &
         ncpw
   IMPLICIT NONE(TYPE, EXTERNAL)
   !     ---------------------------------------

   !     DSS LENGTHS AND SIZES COMMON BLOCK

   INTEGER :: nwpw, nrecl, nsecrc, nprogc, nprog, &
         ndssc, ndss, nversc, nvers, ntagc, ntag, npflag, ndatec, &
         ndate, ntimec, ntime, nkey, nperm, nlbin, ninfo, nfiles, nunit, &
         nldata, ncomp, ntagbk, icomp, iqual, idunit, nsize, npassc, npass, jeoffl
   !     ---------------------------------------
   DATA NUnit/70/

   DATA NFiles/0/

   DATA IDunit/0/

   DATA NLdata/ -1/

END MODULE hec_zdssnz_state
