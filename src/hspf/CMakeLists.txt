
add_executable(hspf
                   hspfbat.f
                   hspsta.f
              )

target_link_libraries(hspf
                          hspf_lib
                          hec
                     )

install(TARGETS hspf RUNTIME DESTINATION bin)
