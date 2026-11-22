add_executable(hspf90 HSPFBAT.F90 HSPSTA.F90)

target_link_libraries(hspf90 hspf90_lib hec)

install(TARGETS hspf90 RUNTIME DESTINATION bin)
