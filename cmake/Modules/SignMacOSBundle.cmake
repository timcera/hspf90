set(_sign_prefix "$ENV{DESTDIR}${CMAKE_INSTALL_PREFIX}")

function(sign_macos_item item)
  execute_process(COMMAND codesign --force --sign - "${item}"
                  RESULT_VARIABLE sign_result)
  if(NOT sign_result STREQUAL "0")
    message(FATAL_ERROR "Could not ad-hoc sign ${item}: ${sign_result}")
  endif()
endfunction()

cmake_policy(PUSH)
cmake_policy(SET CMP0009 NEW)
file(
  GLOB_RECURSE _embedded
  LIST_DIRECTORIES TRUE
  "${_sign_prefix}/bin/Frameworks/*")
cmake_policy(POP)
# A descending path order signs nested code before its containing framework.
list(SORT _embedded ORDER DESCENDING)
foreach(item IN LISTS _embedded)
  if(NOT IS_SYMLINK "${item}")
    if((IS_DIRECTORY "${item}" AND item MATCHES "\\.framework$")
       OR (NOT IS_DIRECTORY "${item}" AND item MATCHES "\\.dylib$"))
      sign_macos_item("${item}")
    endif()
  endif()
endforeach()

file(GLOB _libraries "${_sign_prefix}/lib/*.dylib")
file(GLOB _executables "${_sign_prefix}/bin/*")
foreach(item IN LISTS _libraries _executables)
  if(NOT IS_DIRECTORY "${item}" AND NOT IS_SYMLINK "${item}")
    sign_macos_item("${item}")
  endif()
endforeach()
