# Makefile for eieio

# This file is part of XEmacs.

# XEmacs is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the
# Free Software Foundation; either version 2, or (at your option) any
# later version.

# XEmacs is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
# FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
# for more details.

# You should have received a copy of the GNU General Public License
# along with XEmacs; see the file COPYING.  If not, write to
# the Free Software Foundation, Inc., 59 Temple Place - Suite 330,
# Boston, MA 02111-1307, USA.

VERSION = 1.10
AUTHOR_VERSION = 1.0pre4
MAINTAINER = XEmacs Development Team <xemacs-beta@xemacs.org>
AUTHOR = Eric Ludlam <zappo@gnu.org>
PACKAGE = eieio
PKG_TYPE = regular
REQUIRES = xemacs-base edebug cedet-common speedbar
CATEGORY = standard

ELCS = eieio-comp.elc eieio.elc eieio-opt.elc eieio-custom.elc \
	eieio-doc.elc eieio-base.elc tree.elc call-tree.elc \
	chart.elc eieio-speedbar.elc linemark.elc \
	eieio-load.elc lmcompile.elc 

STANDARD_DOCS = t

EXTRA_SOURCES = INSTALL Project.ede eieio-tests.el eieio-test-methodinvoke.el

include ../../XEmacs.rules


