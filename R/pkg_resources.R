# +++++++++++++++++++++++++ R package code snippets ++++++++++++++++++++++++++ #
# put global package snippets resources used in Rmod here

Pkg_resources = list()

Pkg_resources[["NAMESPACE"]] =

r"{export(init)
import(Matrix)
import(RcppEigen)
import(geigen)
importFrom(Rcpp,evalCpp)}"

Pkg_resources[["NAMESPACE_RMOD"]] =

r"{export(init)
import(Matrix)
import(RcppEigen)
import(Rmod)
import(geigen)
importFrom(Rcpp,evalCpp)}"

Pkg_resources[["Makevars"]] =

r"{CXX_DETECT := $(shell "$(R_HOME)/bin$(R_ARCH_BIN)/R" CMD config CXX)
PKG_CXXFLAGS = $(SHLIB_OPENMP_CXXFLAGS) $(PCH_INCLUDE)

ifeq "$(findstring clang++, $(CXX_DETECT))" "clang++"
  PKG_CXXFLAGS += -Wall -Wno-ignored-attributes -Wno-unused-variable -Wno-unused-but-set-variable
else ifeq "$(findstring g++, $(CXX_DETECT))" "g++"
  PKG_CXXFLAGS += -Wall -Wno-ignored-attributes -Wno-unused-variable -Wno-unused-but-set-variable -fno-var-tracking-assignments
endif

PKG_LIBS = $(SHLIB_OPENMP_CXXFLAGS)}"

Pkg_resources[["Makefile_tail"]] =

"
.PHONY: compile

STATICLIB = librmod$(STATICLIB_EXT)

compile: $(STATICLIB)

$(STATICLIB): dynamic.o static.o support.o

\t$(AR) $(ARFLAGS) $(STATICLIB) dynamic.o static.o support.o

dynamic.o: dynamic.cpp dynamic.h data.h funcs.h

\t$(CXX) $(R_INCLUDE) $(RCPP_INCLUDE) $(RCPPEIGEN_INCLUDE) $(RMOD_INCLUDE) $(PCH_INCLUDE) $(CXXFLAGS) $(CPPFLAGS) $(CXXPICFLAGS) $(OPENMP) $(WFLAGS) -c dynamic.cpp -o dynamic.o

static.o: static.cpp static.h data.h funcs.h

\t$(CXX) $(R_INCLUDE) $(RCPP_INCLUDE) $(RCPPEIGEN_INCLUDE) $(RMOD_INCLUDE) $(PCH_INCLUDE) $(CXXFLAGS) $(CPPFLAGS) $(CXXPICFLAGS) $(OPENMP) $(WFLAGS) -c static.cpp -o static.o

support.o: support.cpp support.h

\t$(CXX) $(R_INCLUDE) $(RCPP_INCLUDE) $(RCPPEIGEN_INCLUDE) $(RMOD_INCLUDE) $(PCH_INCLUDE) $(CXXFLAGS) $(CPPFLAGS) $(CXXPICFLAGS) $(OPENMP) $(WFLAGS) -c support.cpp -o support.o
"

Pkg_resources[["Makefile_pch"]] =

"
.PHONY: compile

PCHTARGET = $(PCHHEADER)$(PCH_EXT)

compile: $(PCHTARGET)

$(PCHTARGET): $(RCPPEIGEN_INCLUDE_HEADER)

\t$(CXX) $(R_INCLUDE) $(RCPP_INCLUDE) $(RCPPEIGEN_INCLUDE) $(CXXFLAGS) $(CPPFLAGS) $(CXXPICFLAGS) $(OPENMP) $(WFLAGS) -c $(RCPPEIGEN_INCLUDE_HEADER) -o $(PCHTARGET)

"

Pkg_resources[["gitignore"]] = c(

".Rprofile",
".Rhistory",
".RData",
".Ruserdata",
"*.pdf",
"*.html",
"*.tex",
"src/*.o",
"src/*.so",
"src/*.dll",
"inst/doc",
"vignettes/resources"

)

Pkg_resources[["Rproj"]] =

"Version: 1.0

RestoreWorkspace: No
SaveWorkspace: No
AlwaysSaveHistory: Default

EnableCodeIndexing: Yes
Encoding: UTF-8

AutoAppendNewline: Yes
StripTrailingWhitespace: Yes
LineEndingConversion: Posix

"

Pkg_resources[["DESCRIPTION"]] = c(
  "Package"     = NA,
  "Type"        = "Package",
  "Title"       = "What the Package Does (Short Line)",
  "Version"     = "0.1",
  "Date"        = NA,
  "Authors@R"   = "person(\"Your\", \"Name\", role = c(\"aut\", \"cre\"), email = \"your@email.com\")",
  "Description" = "More about what it does (maybe more than one line).",
  "License"     = "What license is it under?",
  "Encoding"    = "UTF-8",
  "Imports"     = NA,
  "LinkingTo"   = NA) |> as.matrix() |> t()

Pkg_resources[["init.Rd"]] =
r"{\name{init}
\alias{init}
\title{Initialize variables and parameters}
\usage{
init(envir = parent.frame())
}
\arguments{
\item{envir}{Environment to initialize in.}
}
\description{
Initialize variables and parameters
}
}"