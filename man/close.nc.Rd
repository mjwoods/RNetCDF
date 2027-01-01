\name{close.nc}

\alias{close.nc}

\title{Close a NetCDF Dataset}

\description{Close an open NetCDF dataset.}

\usage{close.nc(con, ...)}

\arguments{
  \item{con}{Object of class \code{NetCDF} which points to the NetCDF dataset (as returned from \code{\link[RNetCDF]{create.nc}} or \code{\link[RNetCDF]{open.nc}}).}
  \item{...}{Arguments passed to or from other methods (not used).}
}

\details{This function closes an open NetCDF dataset. After closing the dataset, the \code{con} variable is no longer valid and may be removed or reassigned by the user.

If the \code{con} variable is reassigned or becomes undefined before \code{close.nc} is called, the associated dataset is automatically closed when R runs the garbage collector. This mechanism is safe for datasets opened read-only but may result in loss of unwritten data and metadata in datasets opened for writing. 

If errors occur when attempting to reopen a dataset, manually triggering garbage collection via \code{gc()} may help by closing a lost connection. Any remaining connections to the same dataset may need to be refreshed via \code{\link[RNetCDF]{sync.nc}} to detect any changes to the dataset.

To ensure that datasets are closed immediately if errors occur in a script or function, RNetCDF commands can be wrapped in a \code{\link[base]{tryCatch}} function with the \code{finally} argument calling \code{close.nc}, as shown in the examples.
}

\references{\url{https://www.unidata.ucar.edu/software/netcdf}}

\author{Pavel Michna, Milton Woods}

\seealso{
  \code{\link[RNetCDF]{open.nc}} - open an existing NetCDF dataset.

  \code{\link[RNetCDF]{create.nc}} - create a new NetCDF dataset.

  \code{\link[RNetCDF]{sync.nc}} - synchronise a NetCDF dataset.

  \code{\link[base]{tryCatch}} - run final commands even if errors occur.
}

\examples{
# Create a NetCDF dataset
ncfile <- tempfile("close_", fileext=".nc")
ncid <- create.nc(ncfile)
# ... add contents ... then close:
close.nc(ncid)

# Garbage collection closes read-only files without a valid ncid variable:
ncid <- open.nc(ncfile)
rm(ncid)
# gc runs automatically when needed, but we trigger it explicitly for testing:
gc()

# Garbage collection aborts writeable files without a valid ncid variable.
# Note that unwritten data and metadata is lost.
ncid <- open.nc(ncfile, write=TRUE)
rm(ncid)
# gc runs automatically when needed, but we trigger it explicitly for testing:
gc()

# Ensure that writeable file is closed even if errors occur:
tryCatch({
ncid <- open.nc(ncfile, write=TRUE)
# ... Commands that could raise errors ...
},
finally=close.nc(ncid))

## Cleanup:
unlink(ncfile)
}

\keyword{file}
