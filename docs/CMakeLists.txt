# Build the documentation

# This INCLUDE statement provides a functions to set up automatic documentation
if (BUILD_DOCS)
    include(${CMAKE_MODULE_PATH}/MakeFordDocs.cmake)
    add_ford_documentation(ford_docs ford_docs.md)
endif()
