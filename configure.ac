dnl -*- Autoconf -*-

AC_INIT([guile-r0man-home], [0.1])
AC_CONFIG_SRCDIR([modules/r0man/guix/channels.scm])
AC_CONFIG_AUX_DIR([build-aux])
AC_REQUIRE_AUX_FILE([test-driver.scm])
AM_INIT_AUTOMAKE([1.12 gnu tar-ustar silent-rules subdir-objects color-tests parallel-tests -Woverride -Wno-portability])
AM_SILENT_RULES([yes])

AC_CONFIG_FILES([Makefile doc/Makefile])
AC_CONFIG_FILES([pre-inst-env], [chmod +x pre-inst-env])

AC_PROG_SED

dnl Search for 'guile' and 'guild'.  This macro defines
dnl 'GUILE_EFFECTIVE_VERSION'.
GUILE_PKG([3.0])
GUILE_PROGS
GUILE_SITE_DIR
if test "x$GUILD" = "x"; then
   AC_MSG_ERROR(['guild' binary not found; please check your guile-3.x installation.])
fi

dnl Texinfo tooling.  makeinfo is required: the manual is a first-class
dnl build product and `make install' installs r0man-guix-home.info.
dnl AM_INIT_AUTOMAKE has already set MAKEINFO to the `missing' wrapper,
dnl which would make a check of that variable always succeed, so look
dnl for the program under a variable of our own.  texi2pdf is optional
dnl because `make pdf' additionally needs TeX.
AC_CHECK_PROG([have_makeinfo], [makeinfo], [yes], [no])
AS_IF([test "x$have_makeinfo" = xno],
  [AC_MSG_ERROR([makeinfo not found; install GNU Texinfo to build the manual])])

dnl Installation directories for .scm and .go files.
guilemoduledir="${datarootdir}/guile/site/$GUILE_EFFECTIVE_VERSION"
guileobjectdir="${libdir}/guile/$GUILE_EFFECTIVE_VERSION/site-ccache"
AC_SUBST([guilemoduledir])
AC_SUBST([guileobjectdir])

AC_OUTPUT
