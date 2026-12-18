.onLoad <- function(libname, pkgname) {
    ## ChromBackendMzR
    registerValidateObjectFunction("chrom_backend_mz_r",
                                    validateChromBackendMzR)
    registerReadObjectFunction("chrom_backend_mz_r",
                                readChromBackendMzR)
    ## ChromBackendMemory
    # registerValidateObjectFunction("chrom_backend_memory",
    #                                 validateChromBackendMemory)
    # registerReadObjectFunction("chrom_backend_memory", readChromBackendInMemory)
    ## ChromBackendSpectra
    # registerValidateObjectFunction("chrom_backend_spectra",
    #                                 validateChromBackendSpectra)
    # registerReadObjectFunction("chrom_backend_spectra",
    #                             readChromBackendInSpectra)
    ## Chromatograms
    registerValidateObjectFunction("chromatograms",
                                    validateAlabasterChromatograms)
    registerReadObjectFunction("chromatograms", readAlabasterChromatograms)
}
