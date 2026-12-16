# Macros for finding libraries installed by Homebrew or MacPorts.
# M2_BREW_ADD_FLAGS requires $BREW, set by AC_CHECK_PROGS([BREW], [brew], [false]).
# M2_PORT_ADD_FLAGS requires $PORT, set by AC_PATH_PROG([PORT], [port], [false]),
# and $PORT_PREFIX, the MacPorts prefix (usually /opt/local).
# Configure with BREW=false or PORT=false to ignore either one.

dnl M2_ADD_FLAG([DIR], [FLAG], [PREFIX], [SEPARATOR])
dnl adds PREFIXDIR (if DIR exists) to FLAG, separated by SEPARATOR
AC_DEFUN([M2_ADD_FLAG],
    [AS_IF([test -d "$1"], [$2="${$2+$$2$4}$3$1"])])

dnl M2_ADD_FLAGS([LIBDIR], [INCLUDEDIR])
dnl adds:
dnl -LLIBDIR to LDFLAGS,
dnl -IINCLUDEDIR to CPPFLAGS, and
dnl LIBDIR/pkgconfig to PKG_CONFIG_PATH
dnl (each only if the directory exists)
AC_DEFUN([M2_ADD_FLAGS],
    [M2_ADD_FLAG([$1],           [LDFLAGS],         [-L], [ ])
     M2_ADD_FLAG([$2],           [CPPFLAGS],        [-I], [ ])
     M2_ADD_FLAG([$1/pkgconfig], [PKG_CONFIG_PATH], [],   [:])])

dnl M2_BREW_ADD_FLAGS([FORMULA])
dnl calls M2_ADD_FLAGS with the lib and include subdirectories of
dnl $(brew --prefix FORMULA), e.g., for keg-only formulae
AC_DEFUN([M2_BREW_ADD_FLAGS],
    [AS_IF([test "x$BREW" != xfalse],
         [m2_prefix=$($BREW --prefix $1)
          M2_ADD_FLAGS([$m2_prefix/lib], [$m2_prefix/include])])])

dnl M2_PORT_ADD_FLAGS([LIBDIR], [INCLUDEDIR])
dnl calls M2_ADD_FLAGS with $PORT_PREFIX/LIBDIR and $PORT_PREFIX/INCLUDEDIR,
dnl where LIBDIR and INCLUDEDIR default to lib and include
AC_DEFUN([M2_PORT_ADD_FLAGS],
    [AS_IF([test "x$PORT" != xfalse],
         [M2_ADD_FLAGS([$PORT_PREFIX/]m4_default([$1], [lib]),
                       [$PORT_PREFIX/]m4_default([$2], [include]))])])
