   ! CTSLR.INC
   INTEGER :: s_ctslr_dsdsno, s_ctslr_lblsz, s_ctslr_dsfrec, s_ctslr_dslrec, s_ctslr_vofrwd&
         , &
         s_ctslr_voyear, s_ctslr_lastyr, s_ctslr_dssec, s_ctslr_baseyr, s_ctslr_vokey, &
         s_ctslr_keys(100), s_ctslr_name(2), s_ctslr_units, s_ctslr_dscmpr, s_ctslr_yearor, &
         s_ctslr_obstim, s_ctslr_sta(2), s_ctslr_locatn(10), s_ctslr_gapcod, s_ctslr_dsdelt, &
         s_ctslr_nmems, s_ctslr_memnam(2, 20), s_ctslr_msub(20), s_ctslr_mkind(20), s_ctslr_fmt(20)&
         , &
         s_ctslr_dumlab(289)
   REAL :: s_ctslr_dslabl(256), s_ctslr_tbuff(545)

   PUBLIC :: &
         s_ctslr_dsdsno, s_ctslr_lblsz, s_ctslr_dsfrec, s_ctslr_dslrec, s_ctslr_vofrwd, s_ctslr_voyear, &
         s_ctslr_lastyr, s_ctslr_dssec, s_ctslr_baseyr, s_ctslr_vokey, s_ctslr_keys, s_ctslr_name, s_ctslr_units, &
         s_ctslr_dscmpr, s_ctslr_yearor, s_ctslr_obstim, s_ctslr_sta, s_ctslr_locatn, s_ctslr_gapcod, &
         s_ctslr_dsdelt, s_ctslr_nmems, s_ctslr_memnam, s_ctslr_msub, s_ctslr_mkind, s_ctslr_fmt, s_ctslr_dumlab, &
         s_ctslr_dslabl, s_ctslr_tbuff

   EQUIVALENCE(s_ctslr_dsdsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctslr_lblsz, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctslr_dsfrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctslr_dslrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctslr_vofrwd, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctslr_voyear, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctslr_lastyr, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctslr_dssec, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctslr_baseyr, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctslr_vokey, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctslr_keys, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctslr_name, hspf_scratch_storage(111))
   EQUIVALENCE(s_ctslr_units, hspf_scratch_storage(113))
   EQUIVALENCE(s_ctslr_dscmpr, hspf_scratch_storage(114))
   EQUIVALENCE(s_ctslr_yearor, hspf_scratch_storage(115))
   EQUIVALENCE(s_ctslr_obstim, hspf_scratch_storage(116))
   EQUIVALENCE(s_ctslr_sta, hspf_scratch_storage(117))
   EQUIVALENCE(s_ctslr_locatn, hspf_scratch_storage(119))
   EQUIVALENCE(s_ctslr_gapcod, hspf_scratch_storage(129))
   EQUIVALENCE(s_ctslr_dsdelt, hspf_scratch_storage(130))
   EQUIVALENCE(s_ctslr_nmems, hspf_scratch_storage(131))
   EQUIVALENCE(s_ctslr_memnam, hspf_scratch_storage(132))
   EQUIVALENCE(s_ctslr_msub, hspf_scratch_storage(172))
   EQUIVALENCE(s_ctslr_mkind, hspf_scratch_storage(192))
   EQUIVALENCE(s_ctslr_fmt, hspf_scratch_storage(212))
   EQUIVALENCE(s_ctslr_dumlab, hspf_scratch_storage(232))
   EQUIVALENCE(s_ctslr_dsdsno, s_ctslr_dslabl(1)), (s_ctslr_dsdsno, s_ctslr_tbuff(1))
