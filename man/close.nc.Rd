\name{close.nc}

\alias{close.nc}

\title{Close a NetCDF Dataset}

\description{Close an open NetCDF dataset.}

\usage{close.nc(con, ...)}

\arguments{
  \item{con}{Object of class \code{NetCDF} which points to the NetCDF dataset (as returned from \code{\link[RNetCDF]{open.nc}}).}
  \item{...}{Arguments passed to or from other methods (not used).}
}

\details{This function closes an open NetCDF dataset. After closing the dataset, the \code{con} variable is no longer valid and may be removed or reassigned by the user. The numeric value of the \code{con} variable is typically reused when another NetCDF dataset is opened or created.

If the \code{con} variable is reassigned or becomes undefined before \code{close.nc} is called, the associated dataset is automatically closed when R runs the garbage collector. This mechanism is safe for read-only datasets but should not be relied on for datasets open for writing, because unwritten data and metadata will be lost. 

If NetCDF datasets are opened inside a function, any errors raised in the function may cause termination of the function such that the \code{con} variable becomes undefined while the NetCDF dataset remains open. The garbage collector will eventually close the dataset, discarding any unwritten data and metadata. In such cases, closure of the dataset can be ensured by wrapping RNetCDF commands in the \code{\link[base]{tryCatch}} function and calling \code{close.nc} from the \code{finally} argument, as shown in the examples.
}

\references{\url{https://www.unidata.ucar.edu/software/netcdf}}

\author{Pavel Michna, Milton Woods}

\seealso{
  \code{\link{open.nc}} - open an existing NetCDF dataset.

  \code{\link{create.nc}} - create a new NetCDF dataset.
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

# Ensure that writeable file is closed if errors occur:
tryCatch({
ncid <- open.nc(ncfile, write=TRUE)
# ... Commands that could raise errors ...
},
finally=close.nc(ncid))

## Cleanup:
unlink(ncfile)
}

\keyword{file}
