#
# CMakeLists.txt This file is part of HSPF90.
#
# ---------------------------------------------------------------------#
# CMake minimum version                                                #
# ---------------------------------------------------------------------#
cmake_minimum_required(VERSION 3.23)

file(STRINGS "VERSION" HSPF90_VERSION)

# For now, the only supported compile is gfortran
set(CMAKE_Fortran_COMPILER gfortran)

project(
  hspf90
  VERSION ${HSPF90_VERSION}
  DESCRIPTION "Hydrologic Simulation Program - Fortran"
  LANGUAGES Fortran)

# ---------------------------------------------------------------------#
# Build directory check                                                #
# ---------------------------------------------------------------------#
if(${CMAKE_SOURCE_DIR} STREQUAL ${CMAKE_BINARY_DIR})
  message(FATAL_ERROR "Libraries cannot be build in the source directory.")
endif()

enable_language(Fortran)

# Workaround for Ninja + Fortran module scanning on network paths Network paths
# cause JSON file corruption in cmake_ninja_dyndep Disable automatic Fortran
# module dependency tracking
if(MSYSTEM OR WIN32)
  # On Windows/MinGW, disable Fortran module scanning which causes dyndep
  # failures
  set(CMAKE_Fortran_MODDIR_FLAG "")
  set(CMAKE_Fortran_SUBMODULE_SEP "")
endif()

set(BUILD_SHARED_LIBS ON) # Default to shared

set(CMAKE_Fortran_FORMAT FREE)

# ---------------------------------------------------------------------#
# Include subdirectories                                               #
# ---------------------------------------------------------------------#

# Add our local modules to the module path
set(CMAKE_MODULE_PATH "${CMAKE_SOURCE_DIR}/cmake/Modules")

include(${CMAKE_MODULE_PATH}/FortranEnvironment.cmake)

file(GLOB list_of_mod_files "${CMAKE_Fortran_MODULE_DIRECTORY}/include/*.mod")

set_property(DIRECTORY PROPERTY ADDITIONAL_MAKE_CLEAN_FILES
                                ${list_of_mod_files})

# Output a list of compilation commands for source files (useful for on-the-fly
# syntax checking)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# Optional documentation generation
option(BUILD_DOCS "Build documentation" OFF)

# Optional testing
option(BUILD_TESTING "Build tests" OFF)

option(HSPF_RELEASE_PACKAGING "Prepare binaries for release packaging" OFF)
if(HSPF_RELEASE_PACKAGING AND UNIX)
  if(APPLE)
    set(CMAKE_INSTALL_RPATH "@loader_path/../lib")
  else()
    set(CMAKE_INSTALL_RPATH "$ORIGIN/../lib")
  endif()
  set(CMAKE_INSTALL_RPATH_USE_LINK_PATH FALSE)
endif()

include(${CMAKE_MODULE_PATH}/abspath.cmake)

# ##############################################################################
# Define the actual files and folders that make up the build
# ##############################################################################

include(GNUInstallDirs)

set(CMAKE_INSTALL_LIBDIR lib)

# Cross-platform install directories On Windows: DLLs go to bin/ so executables
# can find them On Unix: Libraries go to lib/, executables to bin/
if(WIN32)
  set(INSTALL_LIBDIR bin) # DLLs in bin/
  set(INSTALL_BINDIR bin) # Executables in bin/
else()
  set(INSTALL_LIBDIR ${CMAKE_INSTALL_LIBDIR}) # Unix: lib/
  set(INSTALL_BINDIR ${CMAKE_INSTALL_BINDIR}) # Unix: bin/
endif()

# Define the name of the unit test binary
set(LIBDIR ${CMAKE_INSTALL_FULL_LIBDIR}/${PROJECT_NAME})
set(INCDIR ${CMAKE_INSTALL_FULL_INCLUDEDIR}/${PROJECT_NAME})

if(BUILD_TESTING)
  # Add the source for the unit tests
  enable_testing()
  add_subdirectory(${CMAKE_SOURCE_DIR}/tests)
endif()

# Build the documentation
add_subdirectory(docs)

# Export this project for use by others
set(INSTALL_CONFIGDIR ${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME})

include(CMakePackageConfigHelpers)
write_basic_package_version_file(
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
  VERSION ${HSPF90_VERSION}
  COMPATIBILITY SameMajorVersion)

configure_package_config_file(
  ${CMAKE_CURRENT_LIST_DIR}/cmake/${PROJECT_NAME}Config.cmake.in
  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
  INSTALL_DESTINATION ${INSTALL_CONFIGDIR}
  PATH_VARS INSTALL_CONFIGDIR)

# Install the config and configversion files
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake
              ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
        DESTINATION ${INSTALL_CONFIGDIR})

# Install the documentation
install(
  DIRECTORY ${CMAKE_CURRENT_BINARY_DIR}/docs/
  DESTINATION ${CMAKE_INSTALL_DOCDIR}
  OPTIONAL MESSAGE_NEVER)

set(CONDA_PREFIX "$ENV{CONDA_PREFIX}")

if(CMAKE_INSTALL_PREFIX_INITIALIZED_TO_DEFAULT)
  set_property(CACHE CMAKE_INSTALL_PREFIX PROPERTY VALUE ${CONDA_PREFIX})
endif()

# Fix Windows backslash issues in CMAKE_INSTALL_PREFIX CMake string parsing
# breaks on Windows paths with backslashes (e.g., \U is invalid escape)
string(REPLACE "\\" "/" CMAKE_INSTALL_PREFIX "${CMAKE_INSTALL_PREFIX}")

# ---------------------------------------------------------------#
# Compile HSPF90 library                                         #
# ---------------------------------------------------------------#
add_subdirectory(src/hspf90)

# ---------------------------------------------------------------#
# Compile utility programs                                       #
# ---------------------------------------------------------------#
add_subdirectory(src/utils)

# ---------------------------------------------------------------#
# Include message code and create message files                  #
# ---------------------------------------------------------------#
add_subdirectory(src/msg)

if(HSPF_RELEASE_PACKAGING)
  install(FILES LICENSE.md DESTINATION ${CMAKE_INSTALL_DOCDIR})

  if(WIN32)
    get_filename_component(_compiler_dir "${CMAKE_Fortran_COMPILER}" DIRECTORY)
    install(
      RUNTIME_DEPENDENCY_SET hspf_runtime
      DIRECTORIES "${_compiler_dir}"
      PRE_EXCLUDE_REGEXES "api-ms-.*" "ext-ms-.*"
      POST_EXCLUDE_REGEXES ".*[Ww]indows[/\\\\].*"
      RUNTIME DESTINATION ${INSTALL_BINDIR})
  elseif(APPLE)
    install(CODE [[
      include(BundleUtilities)
      # Keep embedded libraries inside the standalone executables' bin bundle.
      function(gp_item_default_embedded_path_override item path_var)
        if(item MATCHES "[^/]+\\.framework/" OR item MATCHES "\\.dylib$")
          set(${path_var} "@executable_path/Frameworks" PARENT_SCOPE)
        endif()
      endfunction()
      foreach(program hspf90 wdimex wdmrx)
        fixup_bundle("$ENV{DESTDIR}${CMAKE_INSTALL_PREFIX}/bin/${program}"
                     "" "$ENV{DESTDIR}${CMAKE_INSTALL_PREFIX}/lib")
      endforeach()
      file(GLOB binaries "$ENV{DESTDIR}${CMAKE_INSTALL_PREFIX}/bin/*"
                         "$ENV{DESTDIR}${CMAKE_INSTALL_PREFIX}/lib/*.dylib")
      foreach(binary IN LISTS binaries)
        if(NOT IS_DIRECTORY "${binary}" AND NOT IS_SYMLINK "${binary}")
          execute_process(COMMAND codesign --force --sign - "${binary}"
                          RESULT_VARIABLE sign_result)
          if(NOT sign_result EQUAL 0)
            message(FATAL_ERROR "Could not ad-hoc sign ${binary}")
          endif()
        endif()
      endforeach()
    ]])
  endif()
endif()

# ---------------------------------------------------------------#
# Include CPack for packaging the project                        #
# ---------------------------------------------------------------#
set(CPACK_PACKAGE_NAME "hspf90")
set(CPACK_PACKAGE_VENDOR "HSPF90 contributors")
set(CPACK_PACKAGE_CONTACT "HSPF90 contributors")
set(CPACK_PACKAGE_DESCRIPTION_SUMMARY "${CMAKE_PROJECT_DESCRIPTION}")
set(CPACK_RESOURCE_FILE_LICENSE "${CMAKE_SOURCE_DIR}/LICENSE.md")
if(HSPF_PACKAGE_PLATFORM)
  set(CPACK_PACKAGE_FILE_NAME
      "${CPACK_PACKAGE_NAME}-${CMAKE_PROJECT_VERSION}-${HSPF_PACKAGE_PLATFORM}")
endif()
if(WIN32)
  set(CPACK_GENERATOR "ZIP;NSIS")
elseif(APPLE)
  set(CPACK_GENERATOR "ZIP")
elseif(CMAKE_SYSTEM_NAME STREQUAL "Linux")
  set(CPACK_GENERATOR "DEB;RPM")
  set(CPACK_PACKAGING_INSTALL_PREFIX "/usr")
  set(CPACK_DEBIAN_PACKAGE_SHLIBDEPS ON)
  set(CPACK_RPM_PACKAGE_LICENSE "AGPL-3.0")
endif()
include(CPack)
