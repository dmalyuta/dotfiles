# Take the build folder out of a library's RUNPATH (or RPATH), as CMake's install does: the
# entries under TREE, which CMake gives what it builds there to find the package's other libraries.
# Other entries stay; with none left, it has none.
#
# Usage: cmake -D FILE=LIBRARY -D TREE=FOLDER -P build-rpath.cmake
#
# Run by patch-library on the library it built, which it takes from the build folder, not from an
# install: with the kept build folder in its RUNPATH, the library would load the package's other
# libraries from there, which are neither patched nor updated, instead of the system's.

file(READ_ELF "${FILE}" RUNPATH runpath RPATH rpath)
set(old "${runpath}")
if(old STREQUAL "")
  set(old "${rpath}")
endif()
if(old STREQUAL "")
  return()
endif()
string(REPLACE ":" ";" entries "${old}")
set(keep "")
foreach(entry IN LISTS entries)
  string(FIND "${entry}" "${TREE}/" at)
  if(NOT entry STREQUAL "" AND NOT at EQUAL 0)
    list(APPEND keep "${entry}")
  endif()
endforeach()
list(JOIN keep ":" new)
if(new STREQUAL "")
  file(RPATH_REMOVE FILE "${FILE}")
elseif(NOT new STREQUAL old)
  file(RPATH_CHANGE FILE "${FILE}" OLD_RPATH "${old}" NEW_RPATH "${new}")
endif()
