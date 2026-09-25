## Regenerates the example .csv and .xlsx files in inst/extdata from the
## .td3 files there, in both layouts that readSamples() accepts:
##   long - columns label and temp (or ri), one row per measurement
##   wide - one column per sample, headed by the sample names
## The *RI files hold refractive indices, converted with the calibration
## line RI = 1.5438 - 0.00037016 T from the original program's .ini file.
##
## Run from the package root:
##   source("data-raw/extdata.R")
## .xlsx files are written with Python's openpyxl (pip install openpyxl),
## since no R package for writing .xlsx is needed anywhere else.

devtools::load_all(".")

extdata = "inst/extdata"
cal = list(intercept = 1.5438, slope = -0.00037016)

samplesOf = function(name, ri = FALSE) {
  samples = readTd3(file.path(extdata, paste0(name, ".td3")))
  if (ri) {
    samples = lapply(samples, function(smp) {
      smp$value = round(applyCalibration(smp$value, cal), 6)
      smp
    })
  }
  samples
}

longTable = function(samples, valueName = "temp") {
  tab = do.call(rbind, lapply(samples, function(smp) {
    data.frame(label = smp$name, value = smp$value)
  }))
  names(tab)[2] = valueName
  tab
}

wideTable = function(samples) {
  n = max(vapply(samples, function(smp) {
    length(smp$value)
  }, integer(1)))
  tab = as.data.frame(lapply(samples, function(smp) {
    c(smp$value, rep(NA, n - length(smp$value)))
  }))
  names(tab) = vapply(samples, `[[`, character(1), "name")
  tab
}

## Write `tab` as inst/extdata/<name>.<ext>
writeExample = function(tab, name, ext) {
  csvPath = file.path(extdata, paste0(name, ".csv"))
  if (ext == "xlsx") {
    csvPath = tempfile(fileext = ".csv")
  }
  utils::write.csv(tab, csvPath, row.names = FALSE, quote = FALSE, na = "")
  if (ext == "xlsx") {
    status = system2("python3", c(
      "-c", shQuote(paste(
        "import csv, sys, openpyxl",
        "wb = openpyxl.Workbook(); ws = wb.active",
        "num = lambda c: float(c) if c.replace('.', '', 1).isdigit() else (c or None)",
        "[ws.append([num(c) for c in row]) for row in csv.reader(open(sys.argv[1]))]",
        "wb.save(sys.argv[2])",
        sep = "\n"
      )),
      csvPath, file.path(extdata, paste0(name, ".xlsx"))
    ))
    stopifnot(status == 0)
  }
  message("Wrote ", name, ".", ext)
}

verify = samplesOf("verify")
writeExample(longTable(verify), "verifyLong", "csv")
writeExample(longTable(verify), "verifyLong", "xlsx")
writeExample(wideTable(verify), "verifyWide", "csv")
writeExample(wideTable(verify), "verifyWide", "xlsx")

writeExample(longTable(samplesOf("case")), "caseLong", "csv")
writeExample(wideTable(samplesOf("case")), "caseWide", "xlsx")
writeExample(longTable(samplesOf("johnston")), "johnstonLong", "xlsx")
writeExample(wideTable(samplesOf("johnston")), "johnstonWide", "csv")
writeExample(longTable(samplesOf("madeup")), "madeupLong", "csv")
writeExample(wideTable(samplesOf("madeup")), "madeupWide", "xlsx")

writeExample(longTable(samplesOf("case", TRUE), "ri"), "caseRI", "csv")
writeExample(wideTable(samplesOf("johnston", TRUE)), "johnstonRI", "xlsx")
