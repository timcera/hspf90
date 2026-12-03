   ! CTSLX.INC
   INTEGER :: s_ctslx_dum0(375)
   INTEGER :: s_ctslx_dsdsno, s_ctslx_lblsz, s_ctslx_dsfrec, s_ctslx_dslrec, s_ctslx_vofrwd&
         , &
         s_ctslx_voyear, s_ctslx_lastyr, s_ctslx_dssec, s_ctslx_baseyr, s_ctslx_vokey, &
         s_ctslx_keys(100), s_ctslx_name(2), s_ctslx_units, s_ctslx_dscmpr, s_ctslx_yearor, &
         s_ctslx_obstim, s_ctslx_sta(2), s_ctslx_locatn(10), s_ctslx_gapcod, s_ctslx_dsdelt, &
         s_ctslx_nmems, s_ctslx_memnam(2, 20), s_ctslx_msub(20), s_ctslx_mkind(20), s_ctslx_fmt(20)&
         , &
         s_ctslx_duml(25), s_ctslx_dum1(289)
   REAL :: s_ctslx_dslabl(256), s_ctslx_tbuff(545)
   INTEGER :: s_ctslx_asvec(2)

   PUBLIC :: &
         s_ctslx_vofrwd, s_ctslx_voyear, s_ctslx_lastyr, s_ctslx_baseyr, s_ctslx_keys, s_ctslx_tbuff

   EQUIVALENCE &
         (s_ctslx_dum0, hspf_scratch_storage(1)), (s_ctslx_dsdsno, hspf_scratch_storage(376)), &
         (s_ctslx_lblsz, hspf_scratch_storage(377)), (s_ctslx_dsfrec, hspf_scratch_storage(378)), &
         (s_ctslx_dslrec, hspf_scratch_storage(379)), (s_ctslx_vofrwd, hspf_scratch_storage(380)), &
         (s_ctslx_voyear, hspf_scratch_storage(381)), (s_ctslx_lastyr, hspf_scratch_storage(382)), &
         (s_ctslx_dssec, hspf_scratch_storage(383)), (s_ctslx_baseyr, hspf_scratch_storage(384)), &
         (s_ctslx_vokey, hspf_scratch_storage(385)), (s_ctslx_keys, hspf_scratch_storage(386)), &
         (s_ctslx_name, hspf_scratch_storage(486)), (s_ctslx_units, hspf_scratch_storage(488)), &
         (s_ctslx_dscmpr, hspf_scratch_storage(489)), (s_ctslx_yearor, hspf_scratch_storage(490)), &
         (s_ctslx_obstim, hspf_scratch_storage(491)), (s_ctslx_sta, hspf_scratch_storage(492)), &
         (s_ctslx_locatn, hspf_scratch_storage(494)), (s_ctslx_gapcod, hspf_scratch_storage(504)), &
         (s_ctslx_dsdelt, hspf_scratch_storage(505)), (s_ctslx_nmems, hspf_scratch_storage(506)), &
         (s_ctslx_memnam, hspf_scratch_storage(507)), (s_ctslx_msub, hspf_scratch_storage(547)), &
         (s_ctslx_mkind, hspf_scratch_storage(567)), (s_ctslx_fmt, hspf_scratch_storage(587)), &
         (s_ctslx_duml, hspf_scratch_storage(607)), (s_ctslx_dum1, hspf_scratch_storage(632))
   EQUIVALENCE(s_ctslx_dsdsno, s_ctslx_dslabl(1)), (s_ctslx_dsdsno, s_ctslx_tbuff(1)), (&
         s_ctslx_dum0(1), &
         s_ctslx_asvec(1))
