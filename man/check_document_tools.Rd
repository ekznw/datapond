\name{check_document_tools}
\alias{check_document_tools}
\alias{setup_document_tools}
\title{Check DataPond document tools}
\usage{
check_document_tools(verify = TRUE, quiet = FALSE)

setup_document_tools(install = TRUE, quiet = FALSE)
}
\arguments{
\item{verify}{Render temporary metadata PDF, development PDF, DOCX and HTML examples. If false, readiness remains unverified.}
\item{quiet}{Suppress printed status and guidance.}
\item{install}{Retained for compatibility. Software installation is manual; this argument no longer installs TinyTeX.}
}
\value{Invisibly, a report containing \code{ready}, \code{checks}, executable probes, the active TeX distribution, and full render \code{logs}.}
\description{Checks Quarto, Quarto's active XeLaTeX, the EKZNW fonts, Python 3.9+ and each document output independently.}
\details{The checker stages temporary documents and does not execute analysis or modify a dataset. Quarto's PDF renderer may install missing LaTeX packages for supported TinyTeX or TeX Live installations. DataPond never installs Quarto or TinyTeX automatically. MiKTeX dependencies must be repaired through MiKTeX Console. \code{DATAPOND_QUARTO} (or \code{QUARTO_PATH}) and \code{DATAPOND_RELEASE_PYTHON} select custom executables. The legacy \code{setup_document_tools()} function performs the same diagnostic check.}
