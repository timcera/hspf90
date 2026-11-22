# The abspath function takes the relative paths in "srcs" and makes them
# absolute and then appends to the list passed in as "append_to_list".
function(abspath srcs append_to_list)
  foreach(src ${srcs})
    get_filename_component(isrc ${src} ABSOLUTE)
    set(lsrcs ${lsrcs} ${isrc})
  endforeach()

  set(${append_to_list}
      "${${append_to_list}}" ${lsrcs}
      PARENT_SCOPE)
endfunction()
