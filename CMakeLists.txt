#############################################################################
#Copyright (c) 2025,
#
#Distributed under the terms of the Apache Software License 2.0.
#
#The full license is in the file LICENSE, distributed with this software.
#############################################################################

cmake_minimum_required(VERSION 4.2)
project(xeus-haskell)
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

set(XHASKELL_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/xhaskell")
set(XHASKELL_COMMON_DIR "${XHASKELL_SOURCE_DIR}/common")
set(XHASKELL_MICROHS_DIR "${XHASKELL_SOURCE_DIR}/microhs")
set(XHASKELL_GHC_DIR "${XHASKELL_SOURCE_DIR}/ghc")

set(CMAKE_MODULE_PATH "${CMAKE_CURRENT_SOURCE_DIR}/cmake;${CMAKE_MODULE_PATH}")

set(XEUS_HASKELL_INCLUDE_DIRS
    "${XHASKELL_COMMON_DIR}/include"
    "${XHASKELL_MICROHS_DIR}/include"
)

if(NOT DEFINED XEUS_HASKELL_MICROHS_VERSION)
    set(XEUS_HASKELL_MICROHS_VERSION "v0.17.11.0" CACHE STRING "MicroHs tag to fetch")
endif()

option(XEUS_HASKELL_BUILD_MICROHS "Build the MicroHs backend" ON)
option(XEUS_HASKELL_BUILD_GHC "Build the GHC Wasm backend" ${EMSCRIPTEN})
if(XEUS_HASKELL_BUILD_GHC AND NOT EMSCRIPTEN)
    message(FATAL_ERROR "GHC requires Emscripten")
endif()
if(NOT XEUS_HASKELL_BUILD_MICROHS AND NOT XEUS_HASKELL_BUILD_GHC)
    message(FATAL_ERROR "Enable at least one Haskell backend")
endif()

set(XEUS_HASKELL_LICENSES_FILE "${CMAKE_CURRENT_SOURCE_DIR}/licenses.toml")
if(XEUS_HASKELL_BUILD_GHC)
    find_package(Python3 COMPONENTS Interpreter REQUIRED)
    execute_process(
        COMMAND "${Python3_EXECUTABLE}" "${CMAKE_CURRENT_SOURCE_DIR}/tools/licenses.py"
            ghc-version --manifest "${XEUS_HASKELL_LICENSES_FILE}"
        OUTPUT_VARIABLE XEUS_HASKELL_GHC_VERSION
        OUTPUT_STRIP_TRAILING_WHITESPACE
        COMMAND_ERROR_IS_FATAL ANY)
endif()

# Versionning
# ===========

file(STRINGS "${XHASKELL_COMMON_DIR}/include/xeus-haskell/xeus_haskell_config.hpp" version_defines
     REGEX "#define XEUS_HASKELL_VERSION_(MAJOR|MINOR|PATCH)")
foreach (ver ${version_defines})
    if (ver MATCHES "#define XEUS_HASKELL_VERSION_(MAJOR|MINOR|PATCH) +([^ ]+)$")
        set(XEUS_HASKELL_VERSION_${CMAKE_MATCH_1} "${CMAKE_MATCH_2}" CACHE INTERNAL "")
    endif ()
endforeach ()
set(${PROJECT_NAME}_VERSION
    ${XEUS_HASKELL_VERSION_MAJOR}.${XEUS_HASKELL_VERSION_MINOR}.${XEUS_HASKELL_VERSION_PATCH})
message(STATUS "Building xeus-haskell v${${PROJECT_NAME}_VERSION}")

# Configuration
# =============

include(GNUInstallDirs)

if(NOT EMSCRIPTEN OR (XEUS_HASKELL_BUILD_MICROHS AND XEUS_HASKELL_BUILD_GHC))
    install(FILES
            "${XEUS_HASKELL_LICENSES_FILE}"
            DESTINATION "${CMAKE_INSTALL_DATADIR}/licenses/xeus-haskell")
elseif(XEUS_HASKELL_BUILD_GHC)
    install(FILES "${XEUS_HASKELL_LICENSES_FILE}" DESTINATION share/licenses/xeus-haskell-ghc)
else()
    install(FILES "${XEUS_HASKELL_LICENSES_FILE}" DESTINATION share/licenses/xeus-haskell-mhs)
endif()

if (NOT DEFINED XEUS_HASKELL_KERNELSPEC_PATH)
    set(XEUS_HASKELL_KERNELSPEC_PATH "${CMAKE_INSTALL_PREFIX}/${CMAKE_INSTALL_BINDIR}/")
endif ()

# Build options
# =============

option(XEUS_HASKELL_BUILD_STATIC "Build xeus-haskell static library" ON)
# CHANGED: default OFF instead of ON
OPTION(XEUS_HASKELL_BUILD_SHARED "Split xhaskell-mhs build into executable and library" OFF)
OPTION(XEUS_HASKELL_BUILD_EXECUTABLE "Build the xhaskell-mhs executable" ON)

OPTION(XEUS_HASKELL_USE_SHARED_XEUS "Link xhaskell-mhs with the xeus shared library (instead of the static library)" ON)
# CHANGED: default OFF instead of ON, so xhaskell-mhs links against xeus-haskell-static
OPTION(XEUS_HASKELL_USE_SHARED_XEUS_HASKELL "Link xhaskell-mhs with the xeus shared library (instead of the static library)" OFF)

if(EMSCRIPTEN)
    add_compile_definitions(XEUS_HASKELL_EMSCRIPTEN_WASM_BUILD)
    message("Build with emscripten")
    SET(XEUS_HASKELL_BUILD_STATIC ON)
    SET(XEUS_HASKELL_BUILD_SHARED OFF)
    SET(XEUS_HASKELL_BUILD_EXECUTABLE OFF)
    SET(XEUS_HASKELL_USE_SHARED_XEUS_HASKELL OFF)
    SET(XEUS_HASKELL_BUILD_TESTS OFF)
endif()

# Dependencies
# ============

set(xeus_REQUIRED_VERSION "6.0.0" CACHE STRING "Minimum xeus version required to build xeus-haskell")

if(EMSCRIPTEN)
    set_property(GLOBAL PROPERTY TARGET_SUPPORTS_SHARED_LIBS TRUE)
    find_package(xeus REQUIRED)
    include(WasmBuildOptions)
    find_package(xeus-lite REQUIRED)
    if(TARGET xeus-static)
        set(XEUS_HASKELL_USE_SHARED_XEUS OFF)
    else()
        set(XEUS_HASKELL_USE_SHARED_XEUS ON)
    endif()
else()
    find_package(xeus ${xeus_REQUIRED_VERSION} REQUIRED)
endif()

# Flags
# =====
include(CheckCXXCompilerFlag)

if (MSVC)
    set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} /wd4251 /wd4141")
    set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} /wd4018 /wd4267 /wd4715 /wd4146 /wd4129")
endif ()

if (CMAKE_CXX_COMPILER_ID MATCHES "Clang" OR CMAKE_CXX_COMPILER_ID MATCHES "GNU" OR CMAKE_CXX_COMPILER_ID MATCHES "Intel")
    if(NOT EMSCRIPTEN)
        set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} -Wunused-parameter -Wextra -Wreorder")
    endif()

    CHECK_CXX_COMPILER_FLAG("-std=c++17" HAS_CPP_17_FLAG)
    if (HAS_CPP_17_FLAG)
        set(CMAKE_CXX_FLAGS "${CMAKE_CXX_FLAGS} -std=c++17")
    else ()
        message(FATAL_ERROR "Unsupported compiler -- xeus requires C++17 support!")
    endif ()
endif ()

if(EMSCRIPTEN)
    # ENV (https://github.com/emscripten-core/emscripten/commit/6d9681ad04f60b41ef6345ab06c29bbc9eeb84e0)
    set(EMSCRIPTEN_FEATURES "${EMSCRIPTEN_FEATURES} -s \"EXTRA_EXPORTED_RUNTIME_METHODS=['ENV']\"")
endif()

include(CheckCXXCompilerFlag)

string(TOUPPER "${CMAKE_BUILD_TYPE}" U_CMAKE_BUILD_TYPE)

set(CMAKE_INSTALL_RPATH "${CMAKE_INSTALL_PREFIX}/lib;${CMAKE_INSTALL_PREFIX}/${CMAKE_INSTALL_LIBDIR}")

macro(xeus_haskell_set_common_options target_name)
    if (MSVC)
        target_compile_options(${target_name} PUBLIC /wd4251 /wd4141)
        target_compile_options(${target_name} PUBLIC /wd4018 /wd4267 /wd4715 /wd4146 /wd4129)
    endif ()

    if (CMAKE_CXX_COMPILER_ID MATCHES "Clang" OR
        CMAKE_CXX_COMPILER_ID MATCHES "GNU" OR
        CMAKE_CXX_COMPILER_ID MATCHES "Intel")

        target_compile_options(${target_name} PUBLIC -Wunused-parameter -Wextra -Wreorder)

        # C++17 flag
        CHECK_CXX_COMPILER_FLAG("-std=c++17" HAS_CPP_17_FLAG)
        if (HAS_CPP_17_FLAG)
            target_compile_features(${target_name} PRIVATE cxx_std_17)
        else ()
            message(FATAL_ERROR "Unsupported compiler -- xeus-haskell requires C++17 support!")
        endif ()
    endif ()

    if (APPLE)
        set_target_properties(${target_name} PROPERTIES
            MACOSX_RPATH ON
        )
    else ()
        set_target_properties(${target_name} PROPERTIES
            BUILD_WITH_INSTALL_RPATH 1
            SKIP_BUILD_RPATH FALSE
        )
    endif ()

    set_target_properties(${target_name} PROPERTIES
        INSTALL_RPATH_USE_LINK_PATH TRUE
    )
endmacro()

if(XEUS_HASKELL_BUILD_MICROHS)
    # Source files
    # ============

    set(XEUS_HASKELL_HEADERS
        "${XHASKELL_COMMON_DIR}/include/xeus-haskell/xeus_haskell_config.hpp"
        "${XHASKELL_MICROHS_DIR}/include/xeus-haskell/xinterpreter.hpp"
    )

    set(XEUS_HASKELL_SRC
        "${XHASKELL_MICROHS_DIR}/src/xinterpreter.cpp"
    )

    set(XEUS_HASKELL_MAIN_SRC
        "${XHASKELL_MICROHS_DIR}/src/main.cpp"
    )

    # MicroHs / mhs_repl integration
    # ==============================

    include(MicroHs)
    fetch_and_build_microhs(MICROHS_BIN MICROHS_SRC_DIR)
    build_and_install_libmhs(${MICROHS_BIN} ${MICROHS_SRC_DIR})

    add_library(mhs_repl_lib STATIC
        "${XHASKELL_MICROHS_DIR}/src/mhs_repl.cpp"
        "${XHASKELL_MICROHS_DIR}/src/mhs_stdout_capture_posix.cpp"
        "${XHASKELL_MICROHS_DIR}/src/mhs_stdout_capture_win.cpp"
    )

    add_dependencies(mhs_repl_lib mhs_obj)

    target_include_directories(mhs_repl_lib
        PUBLIC
            ${MHS_INCLUDE_DIR}
            ${XEUS_HASKELL_INCLUDE_DIRS}
    )

    target_link_libraries(mhs_repl_lib
        PUBLIC ${MHS_OBJ}
    )

    if(EMSCRIPTEN)
        target_compile_options(mhs_repl_lib PRIVATE -fPIC)
    endif()

    # Common kernel options
    macro(xeus_haskell_set_kernel_options target_name)
        if (XEUS_HASKELL_USE_SHARED_XEUS_HASKELL)
            target_link_libraries(${target_name} PRIVATE xeus-haskell)
            if(CMAKE_DL_LIBS)
                target_link_libraries(${target_name} PRIVATE ${CMAKE_DL_LIBS} util)
            endif()
        else ()
            target_link_libraries(${target_name} PRIVATE xeus-haskell-static)
        endif()

        if(NOT EMSCRIPTEN)
            find_package(Threads)
            target_link_libraries(${target_name} PRIVATE ${CMAKE_THREAD_LIBS_INIT})
        endif()
    endmacro()

    # Common macro for shared and static library
    macro(xeus_haskell_create_target target_name linkage output_name)
        string(TOUPPER "${linkage}" linkage_upper)

        if (NOT ${linkage_upper} MATCHES "^(SHARED|STATIC)$")
            message(FATAL_ERROR "Invalid library linkage: ${linkage}")
        endif ()

        add_library(${target_name} ${linkage_upper} ${XEUS_HASKELL_SRC} ${XEUS_HASKELL_HEADERS})
        xeus_haskell_set_common_options(${target_name})

        set_target_properties(${target_name} PROPERTIES
                              PUBLIC_HEADER "${XEUS_HASKELL_HEADERS}"
                              PREFIX ""
                              VERSION ${${PROJECT_NAME}_VERSION}
                              SOVERSION ${XEUS_HASKELL_VERSION_MAJOR}
                              OUTPUT_NAME "lib${output_name}")

        target_compile_definitions(${target_name}
                                   PUBLIC
                                   XEUS_HASKELL_EXPORTS
                                   XEUS_HASKELL_MICROHS_VERSION="${XEUS_HASKELL_MICROHS_VERSION}")

        target_compile_features(${target_name} PRIVATE cxx_std_17)

        target_include_directories(${target_name}
                                   PUBLIC
                                   $<BUILD_INTERFACE:${XHASKELL_COMMON_DIR}/include>
                                   $<BUILD_INTERFACE:${XHASKELL_MICROHS_DIR}/include>
                                   $<INSTALL_INTERFACE:include>)

        if (XEUS_HASKELL_USE_SHARED_XEUS)
            set(XEUS_HASKELL_XEUS_TARGET xeus)
        else ()
            set(XEUS_HASKELL_XEUS_TARGET xeus-static)
        endif ()

        target_link_libraries(${target_name} PUBLIC ${XEUS_HASKELL_XEUS_TARGET})

        target_link_libraries(${target_name} PUBLIC mhs_repl_lib)

        if (WIN32 OR CYGWIN)
            #
        elseif (APPLE)
            target_link_libraries(${target_name} PRIVATE "-undefined dynamic_lookup")
        endif ()
        if(NOT EMSCRIPTEN)
            find_package(Threads) # TODO: add Threads as a dependence of xeus-static?
            target_link_libraries(${target_name} PRIVATE ${CMAKE_THREAD_LIBS_INIT})
        endif()
    endmacro()

    # xeus-haskell
    # ===========

    set(XEUS_HASKELL_TARGETS "")

    if (XEUS_HASKELL_BUILD_SHARED)
        # Build libraries
        xeus_haskell_create_target(xeus-haskell SHARED xeus-haskell)
        list(APPEND XEUS_HASKELL_TARGETS xeus-haskell)
    endif ()

    if (XEUS_HASKELL_BUILD_STATIC)
        # On Windows, a static library should use a different output name
        # to avoid the conflict with the import library of a shared one.
        if (CMAKE_HOST_WIN32)
            xeus_haskell_create_target(xeus-haskell-static STATIC xeus-haskell-static)
        else ()
            xeus_haskell_create_target(xeus-haskell-static STATIC xeus-haskell)
        endif ()
        if(EMSCRIPTEN)
            target_compile_options(xeus-haskell-static PRIVATE -fPIC)
        endif()
        list(APPEND XEUS_HASKELL_TARGETS xeus-haskell-static)
    endif ()

    # xhaskell-mhs (native)
    # =======
    if (XEUS_HASKELL_BUILD_EXECUTABLE)
        find_package(xeus-zmq 1.0.2 REQUIRED)
        add_executable(xhaskell-mhs ${XEUS_HASKELL_MAIN_SRC})
        target_compile_features(xhaskell-mhs PRIVATE cxx_std_17)
        xeus_haskell_set_common_options(xhaskell-mhs)
        xeus_haskell_set_kernel_options(xhaskell-mhs)
        target_link_libraries(xhaskell-mhs PRIVATE xeus-zmq)
        target_link_libraries(xhaskell-mhs PRIVATE mhs_repl_lib)
    endif()
endif()

function(xhaskell_wasm_kernel target)
    xeus_wasm_compile_options(${target})
    xeus_wasm_link_options(${target} "web,worker")
    get_target_property(options ${target} LINK_OPTIONS)
    list(REMOVE_ITEM options "SHELL: -s MAIN_MODULE=1")
    set_property(TARGET ${target} PROPERTY LINK_OPTIONS "${options}")
    if(XEUS_HASKELL_USE_SHARED_XEUS AND target STREQUAL "xhaskell-mhs")
        # Keep only symbols referenced by libxeus.so and the kernel.
        target_link_options(${target} PRIVATE "-sMAIN_MODULE=2")
        target_link_libraries(${target} PRIVATE xeus-lite xeus)
    else()
        # Use the archive directly to avoid the transitive shared xeus dependency.
        get_target_property(archive xeus-lite IMPORTED_LOCATION_RELEASE)
        target_link_libraries(${target} PRIVATE "${archive}" xeus-static)
    endif()
    install(TARGETS ${target} RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
    install(FILES "$<TARGET_FILE_DIR:${target}>/${target}.wasm" DESTINATION ${CMAKE_INSTALL_BINDIR})
endfunction()

if(EMSCRIPTEN AND XEUS_HASKELL_BUILD_MICROHS)
    add_executable(xhaskell-mhs "${XHASKELL_MICROHS_DIR}/src/main_emscripten_kernel.cpp")
    set(display "${XHASKELL_MICROHS_DIR}/haskell/XHaskell/Display.hs")
    set_property(TARGET xhaskell-mhs APPEND PROPERTY LINK_DEPENDS
        "${display}" "${XHASKELL_MICROHS_DIR}/browser/pre.js" "${XHASKELL_COMMON_DIR}/browser/post.js")
    xhaskell_wasm_kernel(xhaskell-mhs)
    XEUS_HASKELL_set_kernel_options(xhaskell-mhs)
    target_link_options(xhaskell-mhs
      PUBLIC "SHELL: -Wno-version-check"
      PRIVATE "--embed-file" "${display}@/usr/lib/haskell-packages/microhs/XHaskell/Display.hs"
      PUBLIC "SHELL: --pre-js ${XHASKELL_MICROHS_DIR}/browser/pre.js"
      PUBLIC "SHELL: --post-js ${XHASKELL_COMMON_DIR}/browser/post.js"
    )
endif()

if(XEUS_HASKELL_BUILD_GHC)
    # JSPI cannot suspend across the JavaScript trampoline of libxeus.so.
    # Build only the missing static target with the same ABI as xeus-lite.
    if(NOT TARGET xeus-static)
        include(FetchContent)
        set(XEUS_BUILD_SHARED_LIBS OFF)
        set(XEUS_BUILD_STATIC_LIBS ON)
        FetchContent_Declare(xeus_static
            URL https://github.com/jupyter-xeus/xeus/archive/refs/tags/7.0.0.tar.gz
            URL_HASH SHA256=07fb32fee566bb3dce0a27dd96eebb5a07e1215801427faf14f63967963c064a
            EXCLUDE_FROM_ALL)
        FetchContent_MakeAvailable(xeus_static)
    endif()
    add_executable(xhaskell-ghc
        "${XHASKELL_GHC_DIR}/src/main_emscripten_ghc_kernel.cpp"
        "${XHASKELL_GHC_DIR}/src/ghc_protocol.cpp"
        "${XHASKELL_GHC_DIR}/src/ghc_protocol.hpp"
        "${XHASKELL_GHC_DIR}/src/xghc_interpreter.cpp"
        "${XHASKELL_GHC_DIR}/src/xghc_interpreter.hpp"
    )
    target_include_directories(xhaskell-ghc PRIVATE "${XHASKELL_COMMON_DIR}/include")
    xhaskell_wasm_kernel(xhaskell-ghc)
    target_compile_features(xhaskell-ghc PRIVATE cxx_std_17)
    target_compile_definitions(xhaskell-ghc PRIVATE
      XEUS_HASKELL_GHC_VERSION="${XEUS_HASKELL_GHC_VERSION}"
    )
    xeus_haskell_set_common_options(xhaskell-ghc)
    target_link_options(xhaskell-ghc
      PUBLIC "SHELL: -Wno-version-check"
      PUBLIC "SHELL: -s EXIT_RUNTIME=0"
      PUBLIC "SHELL: -s JSPI=1"
      PUBLIC "SHELL: --pre-js ${XHASKELL_GHC_DIR}/browser/ghc_support.js"
      PUBLIC "SHELL: --post-js ${XHASKELL_COMMON_DIR}/browser/post.js"
    )
    set_property(TARGET xhaskell-ghc APPEND PROPERTY LINK_DEPENDS
        "${XHASKELL_GHC_DIR}/browser/ghc_support.js"
        "${XHASKELL_COMMON_DIR}/browser/post.js")

    option(XEUS_HASKELL_BUILD_GHC_RESOURCES "Build and install the GHC runtime" ON)
    if(XEUS_HASKELL_BUILD_GHC_RESOURCES)
        set(XEUS_HASKELL_GHC_RESOURCES_DIR
            "${CMAKE_BINARY_DIR}/_deps/ghc/resources"
            CACHE PATH "Path to generated GHC JavaScript-Wasm resources")
        set(XEUS_HASKELL_GHC_RESOURCE_FILES
            browser_wasi_shim.mjs
            browser_wasi_shim.mjs.map
            bsdtar.wasm
            dyld.mjs
            post-link.mjs
            prelude.mjs
            rootfs.tar.zst)

        set(XEUS_HASKELL_GHC_BUILD_DIR
            "${CMAKE_BINARY_DIR}/_deps/ghc"
            CACHE PATH "Build-tree directory for GHC Wasm downloads and resources")

        include("${CMAKE_CURRENT_SOURCE_DIR}/cmake/GhcWasmResources.cmake")
        xhaskell_add_ghc_resources(ghc-resources
            SOURCE_DIR "${XHASKELL_GHC_DIR}"
            RESOURCE_DIR "${XEUS_HASKELL_GHC_RESOURCES_DIR}"
            BUILD_DIR "${XEUS_HASKELL_GHC_BUILD_DIR}"
            RESOURCE_FILES ${XEUS_HASKELL_GHC_RESOURCE_FILES})
        add_dependencies(xhaskell-ghc ghc-resources)
        foreach(XEUS_HASKELL_GHC_RESOURCE_FILE IN LISTS XEUS_HASKELL_GHC_RESOURCE_FILES)
            install(FILES
                    "${XEUS_HASKELL_GHC_RESOURCES_DIR}/${XEUS_HASKELL_GHC_RESOURCE_FILE}"
                    DESTINATION "${CMAKE_INSTALL_DATADIR}/xeus-haskell/ghc")
        endforeach()
    endif()
endif()

function(xhaskell_install_kernel name backend)
    set(src "${backend}/share/jupyter/kernels/${name}")
    set(dst "${CMAKE_CURRENT_BINARY_DIR}/kernels/${name}")
    configure_file("${src}/kernel.json.in" "${dst}/kernel.json" @ONLY)
    foreach(root IN LISTS XJUPYTER_DATA_DIR XEXTRA_JUPYTER_DATA_DIR)
        install(DIRECTORY "${src}/" DESTINATION "${root}/kernels/${name}"
                PATTERN "*.in" EXCLUDE PATTERN "kernel.json" EXCLUDE)
        install(FILES "${dst}/kernel.json" DESTINATION "${root}/kernels/${name}")
    endforeach()
endfunction()

set(XJUPYTER_DATA_DIR "share/jupyter" CACHE STRING "Jupyter data directory")
if(TARGET xhaskell-mhs)
    xhaskell_install_kernel(xhaskell-mhs "${XHASKELL_MICROHS_DIR}")
endif()
if(TARGET xhaskell-ghc)
    xhaskell_install_kernel(xhaskell-ghc "${XHASKELL_GHC_DIR}")
endif()

if(NOT EMSCRIPTEN)
    # Installation
    # ============
    include(CMakePackageConfigHelpers)

    set(XEUS_HASKELL_CMAKECONFIG_INSTALL_DIR "${CMAKE_INSTALL_LIBDIR}/cmake/${PROJECT_NAME}" CACHE STRING "install path for xeus-haskellConfig.cmake")

    # Install xeus-haskell and xeus-haskell-static
    if (XEUS_HASKELL_BUILD_SHARED)
        install(TARGETS ${XEUS_HASKELL_TARGETS}
                EXPORT ${PROJECT_NAME}-targets
                ARCHIVE DESTINATION ${CMAKE_INSTALL_LIBDIR}
                LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}
                RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR}
                PUBLIC_HEADER DESTINATION ${CMAKE_INSTALL_INCLUDEDIR}/xeus-haskell)

        # Makes the project importable from the build directory
        export(EXPORT ${PROJECT_NAME}-targets
               FILE "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Targets.cmake")
    endif ()

    # Install xhaskell-mhs
    if (XEUS_HASKELL_BUILD_EXECUTABLE)
        install(TARGETS xhaskell-mhs
                RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
    endif()

    # Configure 'xeus-haskellConfig.cmake' for a build tree
    set(XEUS_HASKELL_CONFIG_CODE "####### Expanded from \@XEUS_HASKELL_CONFIG_CODE\@ #######\n")
    set(XEUS_HASKELL_CONFIG_CODE "${XEUS_HASKELL_CONFIG_CODE}set(CMAKE_MODULE_PATH \"${CMAKE_CURRENT_SOURCE_DIR}/cmake;\${CMAKE_MODULE_PATH}\")\n")
    set(XEUS_HASKELL_CONFIG_CODE "${XEUS_HASKELL_CONFIG_CODE}##################################################")
    configure_package_config_file("${CMAKE_CURRENT_SOURCE_DIR}/cmake/xeus-haskellConfig.cmake.in"
                                  "${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}Config.cmake"
                                  INSTALL_DESTINATION ${PROJECT_BINARY_DIR})

    # Configure 'xeus-haskellConfig.cmake.in for an install tree
    set(XEUS_HASKELL_CONFIG_CODE "")
    configure_package_config_file("${CMAKE_CURRENT_SOURCE_DIR}/cmake/xeus-haskellConfig.cmake.in"
                                  "${CMAKE_CURRENT_BINARY_DIR}/CMakeFiles/${PROJECT_NAME}Config.cmake"
                                  INSTALL_DESTINATION ${XEUS_HASKELL_CMAKECONFIG_INSTALL_DIR})

    write_basic_package_version_file(${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
                                     VERSION ${${PROJECT_NAME}_VERSION}
                                     COMPATIBILITY AnyNewerVersion)
    install(FILES ${CMAKE_CURRENT_BINARY_DIR}/CMakeFiles/${PROJECT_NAME}Config.cmake
                  ${CMAKE_CURRENT_BINARY_DIR}/${PROJECT_NAME}ConfigVersion.cmake
                  DESTINATION ${XEUS_HASKELL_CMAKECONFIG_INSTALL_DIR})

    if (XEUS_HASKELL_BUILD_SHARED)
        install(EXPORT ${PROJECT_NAME}-targets
                FILE ${PROJECT_NAME}Targets.cmake
                DESTINATION ${XEUS_HASKELL_CMAKECONFIG_INSTALL_DIR})
    endif ()
endif()

# Tier 1 / C++ contracts
# ======================
if(NOT EMSCRIPTEN)
    include(MicroUnitTesting)
    enable_testing()
    fetch_ut()

    add_executable(test_cpp_microhs test/cpp/microhs/test_repl.cpp)
    add_dependencies(test_cpp_microhs mhs_repl_lib)
    target_include_directories(test_cpp_microhs
        PUBLIC
            $<BUILD_INTERFACE:${XHASKELL_COMMON_DIR}/include>
            $<BUILD_INTERFACE:${XHASKELL_MICROHS_DIR}/include>
            $<INSTALL_INTERFACE:include>
        PRIVATE
            ${MHS_INCLUDE_DIR})
    target_compile_definitions(test_cpp_microhs
        PRIVATE MICROHS_RUNTIME_DIR="${MICROHS_SRC_DIR}")
    target_link_libraries(test_cpp_microhs PRIVATE mhs_repl_lib Boost::ut)
    add_test(NAME cpp_microhs_contract COMMAND test_cpp_microhs)
    set_tests_properties(cpp_microhs_contract
        PROPERTIES
            LABELS "tier1;microhs"
            ENVIRONMENT "MHSDIR=${MICROHS_SRC_DIR}")

    add_executable(test_cpp_ghc
        test/cpp/ghc/test_protocol.cpp
        "${XHASKELL_GHC_DIR}/src/ghc_protocol.cpp")
    target_include_directories(test_cpp_ghc
        PRIVATE "${XHASKELL_GHC_DIR}/src")
    target_link_libraries(test_cpp_ghc
        PRIVATE Boost::ut nlohmann_json::nlohmann_json)
    add_test(NAME cpp_ghc_contract COMMAND test_cpp_ghc)
    set_tests_properties(cpp_ghc_contract
        PROPERTIES LABELS "tier1;ghc")
endif()

if(NOT EMSCRIPTEN)
    install(
        DIRECTORY "${XHASKELL_MICROHS_DIR}/haskell/XHaskell/"
        DESTINATION usr/lib/haskell-packages/microhs/XHaskell
    )
endif()
