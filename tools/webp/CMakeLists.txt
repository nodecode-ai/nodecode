cmake_minimum_required(VERSION 3.18)
project(nodecode_webp C)

# The package builders supply this already-downloaded official source archive.
set(WEBP_ARCHIVE "" CACHE FILEPATH "Official libwebp-1.6.0.tar.gz")
set(WEBP_SHA256 "e4ab7009bf0629fd11982d4c2aa83964cf244cffba7347ecd39019a9e38c4564")
file(SHA256 "${WEBP_ARCHIVE}" actual_sha256)
if(NOT actual_sha256 STREQUAL WEBP_SHA256)
  message(FATAL_ERROR "Unexpected libwebp archive digest")
endif()
file(ARCHIVE_EXTRACT INPUT "${WEBP_ARCHIVE}" DESTINATION "${CMAKE_CURRENT_BINARY_DIR}")
set(source "${CMAKE_CURRENT_BINARY_DIR}/libwebp-1.6.0")

# A single native sidecar with the codec linked in. No host DLL, shared
# library, executable, package manager or optional desktop codec at runtime.
set(BUILD_SHARED_LIBS OFF CACHE BOOL "" FORCE)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
set(CMAKE_C_VISIBILITY_PRESET hidden)
# The upstream public C API is private inside this statically linked shim.
add_compile_definitions(WEBP_EXTERN=extern)
set(CMAKE_MSVC_RUNTIME_LIBRARY "MultiThreaded$<$<CONFIG:Debug>:Debug>")
foreach(feature BUILD_ANIM_UTILS BUILD_CWEBP BUILD_DWEBP BUILD_GIF2WEBP
                BUILD_IMG2WEBP BUILD_VWEBP BUILD_WEBPINFO BUILD_LIBWEBPMUX
                BUILD_WEBPMUX BUILD_EXTRAS USE_THREAD)
  set(WEBP_${feature} OFF CACHE BOOL "" FORCE)
endforeach()
add_subdirectory("${source}" libwebp EXCLUDE_FROM_ALL)

add_library(nodecode-webp SHARED webp.c)
target_compile_features(nodecode-webp PRIVATE c_std_99)
target_include_directories(nodecode-webp PRIVATE "${source}/src")
target_link_libraries(nodecode-webp PRIVATE webpdemux webp)
if(WIN32)
  set_target_properties(nodecode-webp PROPERTIES PREFIX "")
elseif(CMAKE_SYSTEM_NAME STREQUAL "Linux")
  target_link_options(nodecode-webp PRIVATE "LINKER:--exclude-libs,ALL")
endif()
install(TARGETS nodecode-webp LIBRARY DESTINATION lib RUNTIME DESTINATION lib)
install(FILES "${source}/COPYING" "${source}/PATENTS" DESTINATION lib/webp)
