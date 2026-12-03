   ! CTSLB.INC
   INTEGER :: s_ctslb_dsdsno, s_ctslb_lblsz, s_ctslb_dsfrec, s_ctslb_dslrec, s_ctslb_vofrwd&
         , &
         s_ctslb_voyear, s_ctslb_lastyr, s_ctslb_dssec, s_ctslb_baseyr, s_ctslb_vokey, &
         s_ctslb_keys(100), s_ctslb_name(2), s_ctslb_units, s_ctslb_dscmpr, s_ctslb_yearor, &
         s_ctslb_obstim, s_ctslb_sta(2), s_ctslb_locatn(10), s_ctslb_gapcod, s_ctslb_dsdelt, &
         s_ctslb_nmems, s_ctslb_memnam(2, 20), s_ctslb_msub(20), s_ctslb_mkind(20), s_ctslb_fmt(20)&
         , &
         s_ctslb_duml(25)
   REAL :: s_ctslb_dslabl(256)

   PUBLIC :: &
         s_ctslb_dsdsno, s_ctslb_lblsz, s_ctslb_dsfrec, s_ctslb_dslrec, s_ctslb_vofrwd, s_ctslb_voyear, &
         s_ctslb_lastyr, s_ctslb_dssec, s_ctslb_baseyr, s_ctslb_vokey, s_ctslb_keys, s_ctslb_name, s_ctslb_units, &
         s_ctslb_dscmpr, s_ctslb_yearor, s_ctslb_obstim, s_ctslb_sta, s_ctslb_locatn, s_ctslb_gapcod, &
         s_ctslb_dsdelt, s_ctslb_nmems, s_ctslb_memnam, s_ctslb_msub, s_ctslb_mkind, s_ctslb_fmt, s_ctslb_duml, &
         s_ctslb_dslabl

   EQUIVALENCE(s_ctslb_dsdsno, hspf_scratch_storage(1))
   EQUIVALENCE(s_ctslb_lblsz, hspf_scratch_storage(2))
   EQUIVALENCE(s_ctslb_dsfrec, hspf_scratch_storage(3))
   EQUIVALENCE(s_ctslb_dslrec, hspf_scratch_storage(4))
   EQUIVALENCE(s_ctslb_vofrwd, hspf_scratch_storage(5))
   EQUIVALENCE(s_ctslb_voyear, hspf_scratch_storage(6))
   EQUIVALENCE(s_ctslb_lastyr, hspf_scratch_storage(7))
   EQUIVALENCE(s_ctslb_dssec, hspf_scratch_storage(8))
   EQUIVALENCE(s_ctslb_baseyr, hspf_scratch_storage(9))
   EQUIVALENCE(s_ctslb_vokey, hspf_scratch_storage(10))
   EQUIVALENCE(s_ctslb_keys, hspf_scratch_storage(11))
   EQUIVALENCE(s_ctslb_name, hspf_scratch_storage(111))
   EQUIVALENCE(s_ctslb_units, hspf_scratch_storage(113))
   EQUIVALENCE(s_ctslb_dscmpr, hspf_scratch_storage(114))
   EQUIVALENCE(s_ctslb_yearor, hspf_scratch_storage(115))
   EQUIVALENCE(s_ctslb_obstim, hspf_scratch_storage(116))
   EQUIVALENCE(s_ctslb_sta, hspf_scratch_storage(117))
   EQUIVALENCE(s_ctslb_locatn, hspf_scratch_storage(119))
   EQUIVALENCE(s_ctslb_gapcod, hspf_scratch_storage(129))
   EQUIVALENCE(s_ctslb_dsdelt, hspf_scratch_storage(130))
   EQUIVALENCE(s_ctslb_nmems, hspf_scratch_storage(131))
   EQUIVALENCE(s_ctslb_memnam, hspf_scratch_storage(132))
   EQUIVALENCE(s_ctslb_msub, hspf_scratch_storage(172))
   EQUIVALENCE(s_ctslb_mkind, hspf_scratch_storage(192))
   EQUIVALENCE(s_ctslb_fmt, hspf_scratch_storage(212))
   EQUIVALENCE(s_ctslb_duml, hspf_scratch_storage(232))
   EQUIVALENCE(s_ctslb_dsdsno, s_ctslb_dslabl(1))
