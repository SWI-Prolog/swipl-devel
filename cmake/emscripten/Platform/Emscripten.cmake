# Wrapper around Emscripten's toolchain file.  Use as
#
#     -DCMAKE_TOOLCHAIN_FILE=<swipl>/cmake/emscripten/Platform/Emscripten.cmake
#
# Emscripten's file warns about lacking shared library support for each
# configure check if CMake is 4.2.0-4.2.5 or 4.3.0-4.3.2.  The WASM build
# uses no shared libraries, so we hide the CMake version while loading it
# and disable shared libraries ourselves.  The file is loaded both as
# toolchain file and as platform module.  The latter is located through
# CMAKE_MODULE_PATH, to which we prepend our directory.

if(DEFINED ENV{EMSDK})
  set(_swipl_emscripten_toolchain
      "$ENV{EMSDK}/upstream/emscripten/cmake/Modules/Platform/Emscripten.cmake")
else()
  find_program(_swipl_emcc emcc REQUIRED NO_CACHE)
  get_filename_component(_swipl_emcc "${_swipl_emcc}" REALPATH)
  get_filename_component(_swipl_emcc "${_swipl_emcc}" DIRECTORY)
  set(_swipl_emscripten_toolchain
      "${_swipl_emcc}/cmake/Modules/Platform/Emscripten.cmake")
  unset(_swipl_emcc)
endif()

if(("${CMAKE_VERSION}" VERSION_GREATER_EQUAL "4.2.0" AND
    "${CMAKE_VERSION}" VERSION_LESS "4.2.6") OR
   ("${CMAKE_VERSION}" VERSION_GREATER_EQUAL "4.3.0" AND
    "${CMAKE_VERSION}" VERSION_LESS "4.3.3"))
  set(_swipl_cmake_version "${CMAKE_VERSION}")
  set(CMAKE_VERSION "4.1.0")
  include("${_swipl_emscripten_toolchain}")
  set(CMAKE_VERSION "${_swipl_cmake_version}")
  unset(_swipl_cmake_version)
  set_property(GLOBAL PROPERTY TARGET_SUPPORTS_SHARED_LIBS FALSE)
else()
  include("${_swipl_emscripten_toolchain}")
endif()
unset(_swipl_emscripten_toolchain)

get_filename_component(_swipl_dir "${CMAKE_CURRENT_LIST_DIR}" DIRECTORY)
if(NOT _swipl_dir IN_LIST CMAKE_MODULE_PATH)
  list(PREPEND CMAKE_MODULE_PATH "${_swipl_dir}")
endif()
unset(_swipl_dir)
