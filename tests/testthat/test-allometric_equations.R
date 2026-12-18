# ---------------------------------------------
# Notes for Martin
# ---------------------------------------------
# Use this file to add and run package tests.
#
# 1. Write a test using the format:
#    test_that("description of test", {
#      expectations
#    })
#
# 2. Make sure the required packages are installed:
#    install.packages("usethis")
#    install.packages("devtools")
#
# 3. After adding your test, run the following in the Console:
#    devtools::test()
#
# This will run all tests in the package and show whether they pass or fail.

# ---------------------------------------------
# Example 1: Simple calculation test
# ---------------------------------------------
test_that("multiplication works", {
  expect_equal(2 * 2, 4)
})

# ---------------------------------------------
# Example 2: Function runs successfully
# ---------------------------------------------
# test_that("SummaryAGWP runs without error", {
#
#   # Load or create some example data
#   data_example <- BiomasaFP::your_example_data
#
#   # Run the function
#   result <- SummaryAGWP(data_example)
#
#   # Check that the output is a data frame
#   expect_true(is.data.frame(result))
# })

# ---------------------------------------------
# Add your tests below
# ---------------------------------------------

#---- Test AGBRezende06 (newly added dry forest equation) ----

##---- 1. test the equation works for 1 tree with specified d and h
test_that("AGBRezende06 works for 1 tree", {
  expect_equal(round(AGBRezende06(d=121, h=3.9),4), round(0.01613620088,4)) ### allow to 4dp
})

# ---------------------------------------------
# Data-dependent tests
# These tests require external CSV files that are only available on certain
# machines. They are skipped automatically when the data files are not present
# (e.g. on CI). To run them locally, ensure the cerrado test data CSVs exist
# at the path below.
# ---------------------------------------------


cerrado_dir <- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/Test_Data_Dry/biomasafp_test_data/cerrado"

if (file.exists(file.path(cerrado_dir, "treedata_cerrado.csv"))) {

  trees <- read.csv(file.path(cerrado_dir, "treedata_cerrado.csv"))
  md    <- read.csv(file.path(cerrado_dir, "plotmd_cerrado.csv"))
  wd    <- read.csv(file.path(cerrado_dir, "wd_cerrado.csv"))
  dat   <- mergefp(trees, md, wd)

  trees_semi<-read.csv2(file.path(cerrado_dir, "csv_types/trees_semicolon.csv"))
  md_semi<-read.csv2(file.path(cerrado_dir, "csv_types/md_semicolon.csv"))
  wd_semi<-read.csv2(file.path(cerrado_dir, "csv_types/wd_semicolon.csv"))

  trees_tab<-read.delim(file.path(cerrado_dir, "csv_types/trees_tab.tsv"))
  md_tab<-read.delim(file.path(cerrado_dir, "csv_types/md_tab.tsv"))
  wd_tab<-read.delim(file.path(cerrado_dir, "csv_types/wd_tab.tsv"))

  trees_utf8<-read.csv(file.path(cerrado_dir, "csv_types/trees_utf8.csv"))
  md_utf8<-read.csv(file.path(cerrado_dir, "csv_types/md_utf8.csv"))
  wd_utf8<-read.csv(file.path(cerrado_dir, "csv_types/wd_utf8.csv"))

  # ---- pre test2:  test that mergefp() function runs successfully
  test_that("1a. mergefp runs without error", {
    result <- mergefp(trees, md, wd)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(trees))
    expect_equal(ncol(result), 47) # 47 = prev version of BiomasaFP + 3 new cols
  })


  test_that("1b. mergefp runs without error for semi colon seperated", {
    result <- mergefp(trees_semi, md_semi, wd_semi)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(trees))
    expect_equal(ncol(result), 47) # 47 = prev version of BiomasaFP + 3 new cols
  })

  test_that("1c. mergefp runs without error for tab seperated", {
    result <- mergefp(trees_tab, md_tab, wd_tab)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(trees))
    expect_equal(ncol(result), 47) # 47 = prev version of BiomasaFP + 3 new cols
  })

  test_that("1d. mergefp runs without error for utf8", {
    result <- mergefp(trees_utf8, md_utf8, wd_utf8)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(trees))
    expect_equal(ncol(result), 47) # 47 = prev version of BiomasaFP + 3 new cols
  })

  test_that("1e. mergefp runs without error for mix of csv types", {
    result <- mergefp(trees, md_utf8, wd_tab)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(trees))
    expect_equal(ncol(result), 47) # 47 = prev version of BiomasaFP + 3 new cols
  })

  # ---- 2. test that calcAGB() function runs successfully

  ##---- 2a. CalcAGB REZENDE06 1 plot single census with only ExtraD no issues single census
  ###----   i) default settings
  test_that(" 2ai. CalcAGB runs without error for Rezende06 1 plot with only ExtraD no issues, default settings", {
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot only has ExtraD (no D)
    result <- CalcAGB(plot5, AGBFun = AGBRezende06)
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot5))
    expect_equal(ncol(result), (47+18)) # 47 = input data plus 18 extra cols
  })

  ###----   ii) select settings (Extra D4)
  test_that("2aii. CalcAGB runs without error for Rezende06 1 plot with only ExtraD no issues, specified Extra.D4", {
    #   # Load or create some example data
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot5, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame with correct no of cols and rows
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot5))
    expect_equal(ncol(result), (47+18)) # 47 = input data plus 18 extra cols
  })

  #####
  ###---- 2a. iii) select settings (Local Height)

  test_that("2aiii. CalcAGB runs without error for Rezende06 1 plot with only ExtraD no issues, local height: extrad.4 and including estimates", {
    #   # Load or create some example data
    plot5 <-dat[dat$PlotCode == "TGP-29", ]# this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot5, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot5, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot5))
    expect_equal(ncol(result), (47+18))
  })



  #####
  ###---- 2a. iv)  select settings (Extra D4 AND Local Height)

  test_that("2aiv. CalcAGB runs without error for Rezende06 1 plot with only ExtraD no issues, specify ExtraD.4 and local height: extrad.4 and including estimates", {
    #   # Load or create some example data
    plot5 <-dat[dat$PlotCode == "TGP-29", ]# this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot5, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot5, AGBFun = AGBRezende06, dbh = "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot5))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ##---- 2b. CalcAGB REZENDE06 1 MULTICENSUS plot with Extra D only no issues
  ###----  i) default settings
  test_that("2bi. CalcAGB runs without error for Rezende06 1 multicensus plot with extra.D4 only, default settings", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot2, AGBFun = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot2))
    expect_equal(ncol(result), (47+18))
  })

  ###---- 2b. ii) select settings ExtraD
  test_that("2bii. CalcAGB runs without error for Rezende06 1 multicensus plot with extra.D4 only, specified Extra.D4", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot2, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot2))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ###---- 2b. iii)  select settings (Local Height)

  test_that("2biii. CalcAGB runs without error for Rezende06 1 multicensus plot with only ExtraD no issues, local height: extrad.4 and including estimates", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot2, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot2, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot2))
    expect_equal(ncol(result), (47+18))
  })


  #####
  ###---- 2b. iv)  select settings (Extra D4 AND Local Height)

  test_that("2biv. CalcAGB runs without error for Rezende06 1 multicensus plot with only ExtraD no issues, specify ExtraD.4 and local height: extrad.4 and including estimates", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot2, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot2, AGBFun = AGBRezende06, dbh = "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot2))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ##---- 2c. CalcAGB REZENDE06 1 MULTICENSUS plot with both Ds no issues
  ###----  i) default settings
  test_that("2ci. CalcAGB runs without error for Rezende06 1 multicensus plot both Ds, default settings", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot1, AGBFun = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot1))
    expect_equal(ncol(result), (47+18))
  })



  #####
  ###----2c.ii) specified dbh = Extra.D4
  test_that("2cii. CalcAGB runs without error for Rezende06 1 multicensus plot both Ds, dbh= Extra.D4", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot1, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot1))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ###---- 2c. iii)  select settings (Local Height)
  test_that("2ciii. CalcAGB runs without error for Rezende06 1 multicensus plot both Ds, local height with no specifications", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot1, no.plot=FALSE, f5.exclude.codes = NULL) # note this will run on D as ExtraD not specified
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot1, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot1))
    expect_equal(ncol(result), (47+18))
  })



  ###  attempt repeat but using extra d4 for local heights and estimated heights

  test_that("2ciiiv2. CalcAGB runs without error for Rezende06 1 multicensus plot both Ds, local height with local heights on extrad4", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot1, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot1, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot1))
    expect_equal(ncol(result), (47+18))
  })

  # THIS NOW WORKS WITH Extra.D4 and using estimated heights

  #####
  ###---- 2c. iv)  select settings (Extra D4 AND Local Height)
  test_that("2civ. CalcAGB runs without error for Rezende06 1 multicensus plot both Ds, select Extra.D4 and local height", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot1, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot1, AGBFun = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot1))
    expect_equal(ncol(result), (47+18))
  })

  ####
  ##---- 2d. CalcAGB REZENDE06 1 MULTICENSUS plot without ExtraDs
  ###----  i) default settings
  test_that("2di. CalcAGB runs without error for Rezende06 1 multicensus plot lacking ExtraD4, default settings", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no ExtraD)
    result <- CalcAGB(plot3, AGBFun = AGBRezende06) #, dbh = "Extra.D4") #, height.data = "Height")
      # Check that the output is a data frame
      expect_true(is.data.frame(result))
      expect_equal(nrow(result), nrow(plot3))
      expect_equal(ncol(result), (47+18))
      #expect_error(
      #  CalcAGB(plot3, AGBFun = AGBRezende06)
    #)
  })

  #test2di<-CalcAGB(plot3, AGBFun = AGBRezende06)
  #####
  ###---- 2d.ii) specified dbh = Extra.D4
  test_that("2dii. CalcAGB runs without error for Rezende06 1 multicensus lacking Extra.D4, dbh= Extra.D4", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot3, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
      # Check that the output is a data frame
    expect_true(is.data.frame(result))
   expect_equal(nrow(result), nrow(plot3))
   expect_equal(ncol(result), (47+18))
    #expect_error(
    #  CalcAGB(plot3, AGBFun = AGBRezende06, dbh = "Extra.D4")
   # )

  })

  #test2dii<-CalcAGB(plot3, AGBFun = AGBRezende06, dbh = "Extra.D4")

  #####
  ###---- 2d. iii)  select settings (Local Height)
  test_that("2diii. CalcAGB runs without error for Rezende06 1 multicensus plot lacking extra.D4, local height no specifications on local height (default)", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no Extra D)
    hts<-local.heights(plot3, no.plot=FALSE, f5.exclude.codes = NULL) # note that this doesn't specify Extra.D4 as no Extra.D4 values in this plot
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot3, AGBFun = AGBRezende06, height.data = h.params)
    # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot3))
    expect_equal(ncol(result), (47+18))
    #expect_error(
     # CalcAGB(plot3, AGBFun = AGBRezende06, height.data = h.params)
    #)

  })

 #test2diii<- CalcAGB(plot3, AGBFun = AGBRezende06, height.data = h.params)
  #####
  ###---- 2d. iv)  select settings (Extra D4 AND Local Height)
  # note that not possible to run local heights on ExtraD4 because no extra.D4 in dataset
  test_that("2div. local heights returns an error for Rezende06 1 multicensus plot lacking Extra.D4, select Extra.D4 ", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has ExtraD (no D)
    expect_error(
      local.heights(plot3, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    )

  })




  ####
  ##---- 2e. CalcAGB REZENDE06 1 MULTICENSUS plot With issues: NO RECRUITS
  ###----  i) default settings
  test_that("2ei. CalcAGB runs without error for Rezende06 1 multicensus plot no recruits, default settings", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot7, AGBFun = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot7))
    expect_equal(ncol(result), (47+18))
  })


  #####
  ###---- 2e.ii) specified dbh = Extra.D4
  test_that("2eii. CalcAGB runs without error for Rezende06 1 multicensus no recruits, dbh= Extra.D4", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- CalcAGB(plot7, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot7))
    expect_equal(ncol(result), (47+18))
  })


  #####
  ###---- 2e. iii)  select settings (Local Height)
  test_that("2eiii. CalcAGB runs without error for Rezende06 1 multicensus no recruits, local height", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot7, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot7, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot7))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ###---- 2e. iv)  select settings (Extra D4 AND Local Height)
  test_that("2eiv. CalcAGB runs without error for Rezende06 1 multicensus plot no recruits, select Extra.D4 and local height", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot7, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(plot7, AGBFun = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(plot7))
    expect_equal(ncol(result), (47+18))
  })


  ####
  ##---- 2f. CalcAGB REZENDE06 ALL PLOTS together
  ###----  i) default settings
  test_that("2fi. CalcAGB runs without error for Rezende06 all test plots, default settings", {
    #   # Load or create some example data
    dat
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(dat))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ###---- 2f.ii) specified dbh = Extra.D4
  test_that("2fii. CalcAGB runs without error for Rezende06 1 multicensus no recruits, dbh= Extra.D4", {
    #   # Load or create some example data
    dat
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(dat))
    expect_equal(ncol(result), (47+18))
  })


  #####
  ###---- 2f. iii)  select settings (Local Height)
  test_that("2fiii. CalcAGB runs without error for Rezende06 1 multicensus no recruits, local height", {
    #   # Load or create some example data
    hts<-local.heights(dat, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(dat))
    expect_equal(ncol(result), (47+18))
  })

  #####
  ###---- 2f. iv)  select settings (Extra D4 AND Local Height)
  test_that("2fiv. CalcAGB runs without error for Rezende06 1 multicensus plot no recruits, select Extra.D4 and local height", {
    #   # Load or create some example data
    hts<-local.heights(dat, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), nrow(dat))
    expect_equal(ncol(result), (47+18))
  })

  ############################################

  #----3. test the equation results for CalcAGB() for all plots with extra diameter specified is the same as default (no d specified)
  #
  #-

  test_that("3. CalcAGB uses correct default diameter (Extra.D4) for Rezende06", {
    #
    #   # Load or create some data
    dat
    #    Run the function
    result1 <- CalcAGB(dat, AGBFun = AGBRezende06)
    result2 <- CalcAGB(dat, AGBFun = AGBRezende06, dbh = "Extra.D4")
    #
    #   # Check that the output is a data frame
    expect_equal(result1$AGBInd, result2$AGBInd)
  })


  ################### NOTE THAT THIS WILL NEED REWRITING TO CHECK DEFAULT HEIGHTS CORRECT TOO ONCE MS DEVELOPED

  ###########################################

  #---- test the equation results for CalcAGB() all plots

  ##---- 4 a. test the equation results for CalcAGB() all plots match manual workings in the same file default settings (unable to test real heights as will only run on height parameters (not heights)
  #

  test_that("4a CalcAGB results for Rezende06 match the manual workings in the same file (default settings)", {
    #
    #   # Load or create some data
    dat
    pre_manualworkings<-CalcAGB(dat, AGBFun = AGBRezende06)
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06)
    resultmanualworkings <- transform(pre_manualworkings,
      AGBInd_manual = ifelse(Extra.D4 == 0 | F1 == 0, NA,
                             (-0.49129 + 0.02912 * ((Extra.D4/10) ^2 ) * HtF) / 1000))
    #   # Check that the output results for CalcAGB AGBind are correct
    expect_equal(round(result$AGBind,6), round(resultmanualworkings$AGBInd_manual,6))
  })

  #write.csv(resultmanualworkings, "C:/Users/georg/OneDrive - University of Leeds/Git_link_research/ForestPlotsTeam/TeamMembers/Georgia/BiomasaFP/Biomasa_Test_MSVisit/BiomasaFP_test_GP_NG_May2026/input_11June26/coding_checks_cerrado/resultmanualworkings_RezendeCalcAGB9Oct.csv")


  ##----4 b. test the equation results for CalcAGB() all plots match manual workings in the same file local heights
  #
  #

  test_that("4bi. CalcAGB results for Rezende06 match the manual workings in the same file (local heights with no D specified)", {
    #
    #   # Load or create some data
    dat
    hts<-local.heights(dat, no.plot=FALSE, f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    pre_manualworkings4b1<-CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    #    Run the function
    result4b1 <- CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    resultmanualworkings4b1 <- transform(pre_manualworkings4b1,
      AGBInd_manual = ifelse(Extra.D4 == 0 | F1 == 0, NA,
                             (-0.49129 + 0.02912 * ((Extra.D4/10) ^2 ) * HtF) / 1000))
    #   # Check that the output is a data frame
    expect_equal(round(result4b1$AGBind,6), round(resultmanualworkings4b1$AGBInd_manual,6))
  })


  ## retest using ExtraD4 and local heights: extraD4 specified

  test_that("4bii. CalcAGB results for Rezende06 match the manual workings in the same file (local heights with extraD4 specified in local heights)", {
    #
    #   # Load or create some data
    dat
    hts<-local.heights(dat, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    pre_manualworkings4b2<-CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    #    Run the function
    result4b2 <- CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    resultmanualworkings4b2 <- transform(pre_manualworkings4b2,
      AGBInd_manual = ifelse(Extra.D4 == 0 | F1 == 0, NA,
                             (-0.49129 + 0.02912 * ((Extra.D4/10) ^2 ) * HtF) / 1000))
    #   # Check that the output is a data frame
    expect_equal(round(result4b2$AGBind,6), round(resultmanualworkings4b2$AGBInd_manual,6))
  })

  #write.csv(result4b1, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/result4b1.csv", na="")
  #write.csv(result4b2, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/result4b2_9Oct.csv", na="")
  #write.csv(resultmanualworkings4b1, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/resultmanualworkings4b1.csv", na="")
  #write.csv(resultmanualworkings4b2, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/resultmanualworkings4b2_9Oct.csv", na="")
  #write.csv(resultmanualworkings4b1, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/resultmanualworkings4b1_14Oct2026.csv", na="")
  #write.csv(resultmanualworkings4b2, "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/local_heights/testing_results_20Aug2026/resultmanualworkings4b2_14Oct2026.csv", na="")


  ##----4 c. test the equation results for CalcAGB() all plots default settings only contain NA for trees that are dead or have Extra.D4 = 0 or Extra.D4 = NA
  #
  #

  test_that("4c. CalcAGB results for Rezende06 (default settings) only have NA for dead trees or trees with 0 or NA Extra.D4", {
    result <- CalcAGB(dat, AGBFun = AGBRezende06)
    na_condition <- result$F1 == 0 | is.na(result$Extra.D4) | result$Extra.D4 == 0
    # Rows meeting the condition should have NA AGBind
    expect_true(all(is.na(result$AGBind[na_condition])))
    # All other rows should have non-NA AGBind
    expect_true(all(!is.na(result$AGBind[!na_condition])))
  })

  ##----4 d. test the equation results for CalcAGB() all plots local heights only contain NA for trees that are dead or have Extra.D4 = 0 or Extra.D4 = NA
  #
  #

  test_that("4d. CalcAGB results for Rezende06 (local heights with ExtraD4 and including estimates) only have NA for dead trees or trees with 0 or NA Extra.D4", {

    dat
    hts<-local.heights(dat, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(dat, AGBFun = AGBRezende06, height.data = h.params)
    na_condition <- result$F1 == 0 | is.na(result$Extra.D4) | result$Extra.D4 == 0
    # Rows meeting the condition should have NA AGBind
    expect_true(all(is.na(result$AGBind[na_condition])))
    # All other rows should have non-NA AGBind
    expect_true(all(!is.na(result$AGBind[!na_condition])))
  })

  #write.csv(result, "C:/Users/georg/OneDrive - University of Leeds/Git_link_research/ForestPlotsTeam/TeamMembers/Georgia/BiomasaFP/Biomasa_Test_MSVisit/BiomasaFP_test_GP_NG_May2026/input_11June26/coding_checks_cerrado/result_RezendeCalcAGB_localheights.csv")

  ##----4 e. test the equation results for CalcAGB() for a plot that only includes ExtraD , local heights only contain NA for trees that are dead or have Extra.D4 = 0 or Extra.D4 = NA
  #

  test_that("4e. CalcAGB results for Rezende06 (local heights with ExtraD4 and including estimates) only have NA for dead trees or trees with 0 or NA Extra.D4 for a plot that only has ExtraDs", {
    dat
    dat_extraDonly <- dat[dat$PlotCode == "TGP-26", ]
    hts<-local.heights(dat_extraDonly, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- CalcAGB(dat_extraDonly, AGBFun = AGBRezende06, height.data = h.params)
    na_condition <- result$F1 == 0 | is.na(result$Extra.D4) | result$Extra.D4 == 0
    # Rows meeting the condition should have NA AGBind
    expect_true(all(is.na(result$AGBind[na_condition])))
    # All other rows should have non-NA AGBind
    expect_true(all(!is.na(result$AGBind[!na_condition])))
  })



  ##----4 f. test the equation results for CalcAGB() DEAD STEMS all plots local heights only contain NA for trees that are dead or have Extra.D4 = 0 or Extra.D4 = NA
  #
  #

  #### NOT YET DONE, ask MS how it works?

  ################################################

  #----5. test the equation works for SummaryAGWP
  #
  #
  ##---- 5.a test the SummaryAGWP runs successfully for Rezende06, 1 plot singlecensus extraD only
  ###----     i) default settings
  test_that("5ai. SummaryAGWP() runs for Rezende06 1 singlecensus plot with only ExtraD no issues, default settings, check warned single census data", {
    #   # Load or create some example data
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot only has ExtraD (no D)
    #    Run the function
    expect_warning(
      result <- SummaryAGWP(plot5, AGBEquation = AGBRezende06),
      "Only single census data was available"
    )
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 1)
    expect_equal(ncol(result), 5)
  })
  # note that prev version of package doesn't run on 1 single census plot so consider changing test result?


  ###---- 5a. ii) select settings ExtraD
  test_that("5aii. SummaryAGWP() runs with warning for Rezende06 1 singlecensus plot with extra.D4 only, specified Extra.D4", {
    #   # Load or create some example data
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    expect_warning(
    result <- SummaryAGWP(plot5, AGBEquation = AGBRezende06, dbh = "Extra.D4"), #, height.data = "Height")
    "Only single census data was available"
    )
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),1)
    expect_equal(ncol(result), 5)
  })

  #####
  ###---- 5a. iii) select settings (Local Height)

  ## NOT YET ABLE TO DO FOR EXTRA.D4 predictor local heights
  test_that("5aiii. SummaryAGWP() runs with warning for Rezende06 1 singlecensus plot with extra.D4 only,  local heights", {
    #   # Load or create some example data
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    hts<-local.heights(plot5, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    expect_warning(
    result <- SummaryAGWP(plot5, AGBEquation = AGBRezende06, #dbh = "Extra.D4",
                          height.data = h.params),
    "Only single census data was available"
    )
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),1)
    expect_equal(ncol(result), 5)
  })


  #####
  ###---- 5a. iv)  select settings (Extra D4 AND Local Height)

  test_that("5aiv. SummaryAGWP() runs with warning for Rezende06 1 singlecensus plot with extra.D4 only, Extra D4 and local heights", {
    #   # Load or create some example data
    plot5 <- dat[dat$PlotCode == "TGP-29", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    hts<-local.heights(plot5, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    expect_warning(
      result <- SummaryAGWP(plot5, AGBEquation = AGBRezende06, dbh = "Extra.D4",
                            height.data = h.params),
      "Only single census data was available"
    )
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),1)
    expect_equal(ncol(result), 5)
  })


  #####
  ##---- 5b. CalcAGB REZENDE06 1 MULTICENSUS plot with Extra D only no issues
  ###----  i) default settings
  test_that("5bi. SummaryAGWP runs without error for Rezende06 1 multicensus plot with extra.D4 only, default settings", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- SummaryAGWP(plot2, AGBEquation = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })

  ###---- 5b. ii) select settings ExtraD
  test_that("5bii. SummaryAGWP runs without error for Rezende06 1 multicensus plot with extra.D4 only, specified Extra.D4", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- SummaryAGWP(plot2, AGBEquation = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })

  #####
  ###---- 5b. iii)  select settings (Local Height)
  test_that("5biii. SummaryAGWP() runs without error for Rezende06 1 multicensus plot with extra.D4 only, specified local heights", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    hts<-local.heights(plot2, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot2, AGBEquation = AGBRezende06, #dbh = "Extra.D4",
                          height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })


  #####
  ###---- 5b. iv)  select settings (Extra D4 AND Local Height)
  test_that("5biv. SummaryAGWP() runs without error for Rezende06 1 multicensus plot with extra.D4 only, specified Extra.D4, local heights", {
    #   # Load or create some example data
    plot2 <- dat[dat$PlotCode == "TGP-26", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    hts<-local.heights(plot2, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot2, AGBEquation = AGBRezende06, dbh = "Extra.D4",
                          height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })


  #####
  ##---- 5c. SummaryAGWP REZENDE06 1 MULTICENSUS plot with both Ds no issues
  ###----  i) default settings
  test_that("5c1. SummaryAGWP runs without error for Rezende06 1 multicensus plot both Ds, default settings", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- SummaryAGWP(plot1, AGBEquation = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })

  #####
  ###----5c.ii) specified dbh = Extra.D4
  test_that("5cii. SummaryAGWP runs without error for Rezende06 1 multicensus plot both Ds, dbh= Extra.D4", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    #    Run the function
    result <- SummaryAGWP(plot1, AGBEquation = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })

  #####
  ###---- 5c. iii)  select settings (Local Height)
  test_that("5ciii. SummaryAGWP runs without error for Rezende06 1 multicensus plot both Ds, local height", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot1, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL )
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot1, AGBEquation = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })

  # NOTE THAT THIS WORKS BUT PERHAPS IS PULLING FROM D4, check in later tests

  #####
  ###---- 5c. iv)  select settings (Extra D4 AND Local Height)
  test_that("5civ. SummaryAGWP runs without error for Rezende06 1 multicensus plot both Ds, select Extra.D4 and local height", {
    #   # Load or create some example data
    plot1 <- dat[dat$PlotCode == "TGP-36", ] # this plot is multicensus and only has ExtraD (no D)
    hts<-local.heights(plot1, no.plot=FALSE, dbh="Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot1, AGBEquation = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })

  ####
  ##---- 5d. SUMMARYAGWP REZENDE06 1 MULTICENSUS plot without ExtraDs
  ###----  i) default settings
  test_that("5di. SummaryAGWP will not run for Rezende06 1 multicensus plot lacking ExtraD4, default settings", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no extra d)
    #    Run the function - expect an error since ExtraD4 is missing
    expect_error(
      SummaryAGWP(plot3, AGBEquation = AGBRezende06),
      "no rows to aggregate" ## NB THIS WARNING WILL NEED UPDATING ONCE MS CREATES A MORE SPECIFIC ONE
    )
  })

  #####
  ###---- 5d.ii) specified dbh = Extra.D4
  test_that("5dii. SummaryAGWP will not run for Rezende06 1 multicensus lacking Extra.D4, dbh= Extra.D4", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no exta d)
    #    Run the function
    expect_error(
      SummaryAGWP(plot3, AGBEquation = AGBRezende06, dbh = "Extra.D4"), #, height.data = "Height")
    "no rows to aggregate"
    )
  })


  #####
  ###---- 5d. iii)  select settings (Local Height)
  test_that("5diii. SUmmaryAGWP will not run for Rezende06 1 multicensus plot lacking extra.D4, local height", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no extra D)
    hts<-local.heights(plot3, no.plot=FALSE, f5.exclude.codes = NULL ) # dbh not specified so that local heights will still run whereas in reality when select Extra.D4 in local heights the function won't work (as not Extra.D4 in data)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function and result
    expect_error(
    SummaryAGWP(plot3, AGBEquation = AGBRezende06, height.data = h.params),
    "no rows to aggregate",
    )

  })

  #####
  ###---- 5d. iv)  select settings (Extra D4 AND Local Height)
  test_that("5div. SummaryAGWP will not run for Rezende06 1 multicensus plot lacking Extra.D4, select Extra.D4 and local height", {
    #   # Load or create some example data
    plot3 <- dat[dat$PlotCode == "TGP-27", ] # this plot is multicensus and only has D (no extra D)
    hts<-local.heights(plot3, no.plot=FALSE, f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function and result
    expect_error(
    SummaryAGWP(plot3, AGBEquation = AGBRezende06, dbh= "Extra.D4", height.data = h.params),
    "no rows to aggregate",
    )
  })


  ####
  ##---- 5e. SummaryAGWP REZENDE06 1 MULTICENSUS plot With issues: NO RECRUITS
  ###----  i) default settings
  test_that("5ei. SummaryAGWP runs without error for Rezende06 1 multicensus plot no recruits, default settings", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and has both Ds but no recruits
    #    Run the function
    result <- SummaryAGWP(plot7, AGBEquation = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })


  #####
  ###---- 5e.ii) specified dbh = Extra.D4
  test_that("5eii. SummaryAGWP runs without error for Rezende06 1 multicensus no recruits, dbh= Extra.D4", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and has both Ds but no recruits
    #    Run the function
    result <- SummaryAGWP(plot7, AGBEquation = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })


  #####
  ###---- 5e. iii)  select settings (Local Height)
  test_that("5eiii. SummaryAGWP runs without error for Rezende06 1 multicensus no recruits, local height", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and has both Ds but no recruits
    hts<-local.heights(plot7, no.plot=FALSE, dbh= "Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot7, AGBEquation = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 2)
    expect_equal(ncol(result), 20)
  })

  #####
  ###---- 5e. iv)  select settings (Extra D4 AND Local Height)
  test_that("5eiv. SummaryAGWP runs without error for Rezende06 1 multicensus plot no recruits, select Extra.D4 and local height", {
    #   # Load or create some example data
    plot7 <- dat[dat$PlotCode == "TGP-37", ] # this plot is multicensus and has both Ds but no recruits
    hts<-local.heights(plot7, no.plot=FALSE, dbh= "Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(plot7, AGBEquation = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result),2)
    expect_equal(ncol(result), 20)
  })


  ####
  ##---- 5f. CalcAGB REZENDE06 ALL PLOTS together #### All 5f tests will need editing to also expect a warning that some plots missing once MS has added this, for now runs but only includes plots with ExtraDs and no warning
  ###----  i) default settings
  test_that("5fi. Summary AGWP runs without error for Rezende06 all test plots, default settings", {
    #   # Load or create some example data
    dat
    #    Run the function
    result <- SummaryAGWP(dat, AGBEquation = AGBRezende06 )#, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 10) # prev was 13 but edited to 10 to exclude the plots with D only which are missing from the results. edit to also include a warning that some plots are missing once MS has added this
    expect_equal(ncol(result), 20)
  })


  #####
  ###---- 5f.ii) specified dbh = Extra.D4
  test_that("5fii. SummaryAGWP runs without error for Rezende06 1 multicensus no recruits, dbh= Extra.D4", {
    #   # Load or create some example data
    dat
    #    Run the function
    result <- SummaryAGWP(dat, AGBEquation = AGBRezende06, dbh = "Extra.D4") #, height.data = "Height")
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 10)
    expect_equal(ncol(result), 20)
  })

  #####
  ###---- 5f. iii)  select settings (Local Height)
  test_that("5fiii. SummaryAGWP runs without error for Rezende06 1 multicensus no recruits, local height", {
    #   # Load or create some example data

    hts<-local.heights(dat, no.plot=FALSE, dbh= "Extra.D4", f5.exclude.codes = NULL )
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(dat, AGBEquation = AGBRezende06, height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 10)
    expect_equal(ncol(result), 20)
  })

  #####
  ###---- 5f. iv)  select settings (Extra D4 AND Local Height)
  test_that("5fiv. SummaryAGWP runs without error for Rezende06 1 multicensus plot no recruits, select Extra.D4 and local height", {
    #   # Load or create some example data
    hts<-local.heights(dat, no.plot=FALSE, dbh= "Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result <- SummaryAGWP(dat, AGBEquation = AGBRezende06, dbh= "Extra.D4", height.data = h.params)
    #   # Check that the output is a data frame
    expect_true(is.data.frame(result))
    expect_equal(nrow(result), 10)
    expect_equal(ncol(result), 20)
  })





  ##############################################


  #----6. test the equation results for SummaryAGWP() for all plots with extra diameter specified is the same as default (no d specified)
  #
  #-

  test_that("6a. SummaryAGWP uses correct default diameter (Extra.D4) for Rezende06", {
    #
    #   # Load or create some data
    dat
    #    Run the function
    result1 <- SummaryAGWP(dat, AGBEquation = AGBRezende06)
    result2 <- SummaryAGWP(dat, AGBEquation = AGBRezende06, dbh = "Extra.D4")
    #
    #   # Check that the output is a data frame
    expect_equal(result1, result2)
  })


  test_that("6b. SummaryAGWP uses correct default diameter (Extra.D4) for Rezende06 when local heights are also specified" , {
    #
    #   # Load or create some data
    dat
    hts<-local.heights(dat, no.plot=FALSE, dbh= "Extra.D4", f5.exclude.codes = NULL)
    h.params<-hd.simplify(hts[[1]])
    #    Run the function
    result1 <- SummaryAGWP(dat, AGBEquation = AGBRezende06, height.data = h.params)
    result2 <- SummaryAGWP(dat, AGBEquation = AGBRezende06, height.data = h.params, dbh = "Extra.D4")
    #
    #   # Check that the output is a data frame
    expect_equal(result1, result2)
  })

  ################### NOTE THAT THIS WILL NEED REWRITING TO CHECK DEFAULT HEIGHTS CORRECT TOO ONCE MS DEVELOPED

  #############################################

  #---- 7. test the equation results for SummaryAGWP match the ForestPlots query library (when feldpausch heights used)

  ql_file <- "C:/Users/georg/OneDrive - University of Leeds/Git_link_research/ForestPlotsTeam/TeamMembers/Georgia/BiomasaFP/BiomasaFP_tests/QL_Cerrado_AGB_by_census_on_Extra_D4_Rezende_FPlotsQL.csv"

  if (file.exists(ql_file)) {
    test_that("7. SummaryAGWP AGB all plots for Rezende06 matches the results in ForestPlots Query Library to 3dp", {
      QL <- read.csv(ql_file)
      result <- SummaryAGWP(dat, AGBEquation = AGBRezende06)
      resultsmatched <- merge(result, QL, by.x = c("PlotCode", "Census.No"),
                              by.y = c("PlotCode", "CensusNo"), all = TRUE)
      expect_equal(round(resultsmatched$AGB.ha, 3), resultsmatched$AGB.Rezende.et.al.2006...Mg.DW.Ha.1.)
    })
  }



  #---- 8. test the equation results for summary AGWP are correct

  ###### NOT YET DONE. MS to do?

  ####------------------------------------------------------------####




  ## REPEAT ALL TESTS BUT FOR Chv14 and check get same results in old version of BiomasaFP
  # I think we don't need all tests for Chv14 (?) as just need to check new version default values gives same result as old version with default values?

  #---- 9. test the equation results for  Chave 2014 for all test data match results in old version of package:
  #--- 9a.CalcAGB (default values)

  calcagb_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agb_oldv.csv"

  if (file.exists(calcagb_file)) {
    test_that("9a. CalcAGB all plots for Chave2014 matches the results in BiomasaFP previous version to 6dp (ALL VALUES)", {
      oldcalcagb <- read.csv(calcagb_file)
      result <- CalcAGB(dat, AGBFun=AGBChv14)
      resultsmatched <- merge(result, oldcalcagb, by = c("TreeID", "Census.No"), all = TRUE)
      cols_to_check <- c("Monocot", "PomChange", "Alive", "Snapped", "Recruit",
                         "CensusStemDied", "Dead", "D1_D", "D2_D", "D3_D", "D4_D",
                         "IsSnapped", "a_par", "b_par", "c_par", "Model", "HtF",
                         "Htd", "AGBind", "AGBDead")
      for (col in cols_to_check) {
        new_vals <- resultsmatched[[paste0(col, ".x")]]
        old_vals <- resultsmatched[[paste0(col, ".y")]]
        if (is.numeric(new_vals) && is.numeric(old_vals)) {
          new_vals <- round(new_vals, 6)
          old_vals <- round(old_vals, 6)
        } else {
          # Old values were read from CSV, so types may differ (e.g. factor vs character)
          new_vals <- as.character(new_vals)
          old_vals <- as.character(old_vals)
        }
        expect_equal(new_vals, old_vals,
                     label = paste0(col, " (new)"),
                     expected.label = paste0(col, " (old)"))
      }
    })
  }


  #--- 9b.SummaryAGWP (default values)


  summaryagwp_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_oldv.csv"

  if (file.exists(summaryagwp_file)) {
    test_that("9bi. SummaryAGWP all plots for Chave2014 matches the AGWP.ha.year results in BiomasaFP previous version to 6dp", {
      oldagwp <- read.csv(summaryagwp_file)
      result <- SummaryAGWP(dat, AGBEquation=AGBChv14)
      resultsmatched <- merge(result, oldagwp, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.year.x, 6), round(resultsmatched$AGWP.ha.year.y, 6))
    })
  }



  summaryagwp_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_oldv2.csv" # this doesn't include TGP-37 which has 0 recruits (recruits now handled differently to before). CONSIDER writing a test to test this??

  if (file.exists(summaryagwp_file)) {
    test_that("9bii. SummaryAGWP all plots for Chave2014 matches ALL VALUES results in BiomasaFP previous version to 6dp", {
      oldagwp <- read.csv(summaryagwp_file)
      datminusrecissue <- dat[dat$PlotCode != "TGP-37", ]
      result <- SummaryAGWP(datminusrecissue, AGBEquation=AGBChv14)
      merge_keys <- c("PlotCode", "Census.No")
      resultsmatched <- merge(result, oldagwp, by = merge_keys, all = TRUE)

      # "X" is the row index written by write.csv in the old file
      old_cols <- setdiff(names(oldagwp), "X")
      expect_setequal(names(result), old_cols)

      cols_to_check <- setdiff(intersect(names(result), old_cols), merge_keys)
      first_census <- resultsmatched$Census.No == 1
      for (col in cols_to_check) {
        new_vals <- resultsmatched[[paste0(col, ".x")]]
        old_vals <- resultsmatched[[paste0(col, ".y")]]
        if (is.numeric(new_vals) && is.numeric(old_vals)) {
          new_vals <- round(new_vals, 6)
          old_vals <- round(old_vals, 6)
          # In census 1, the versions differ in using NA vs 0 for surviving stems; treat these as equal for the purpose of this test
          if (col == "SurvivingStems.ha") {
            new_vals[first_census & is.na(new_vals)] <- 0
            old_vals[first_census & is.na(old_vals)] <- 0
          }
        } else {
          new_vals <- as.character(new_vals)
          old_vals <- as.character(old_vals)
        }
        expect_equal(new_vals, old_vals,
                     label = paste0(col, " (new)"),
                     expected.label = paste0(col, " (old)"))
      }
    })
  }



  #---9c. CalcAGB and Summary AGWP with local heights (estimates accepted/F5 replaced with 5 in old version) results old version match new version Chave 2014

  calcagb_heights_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agb_localheights_oldv.csv"

  if (file.exists(calcagb_heights_file)) {
    test_that("9ci. CalcAGB all plots for Chave2014 with local heights matches the results in BiomasaFP previous version to 6dp", {
      oldagblocal<- read.csv(calcagb_heights_file)

      hts<-local.heights(dat, no.plot=FALSE,f5.exclude.codes = NULL )
      h.params<-hd.simplify(hts[[1]])
      #    Run the function
      result <- CalcAGB(dat, AGBFun = AGBChv14, height.data = h.params)
      resultsmatched <- merge(result, oldagblocal, by = c("PlotCode", "Census.No", "TreeID"), all = TRUE)
      expect_equal(round(resultsmatched$AGBind.x, 6), round(resultsmatched$AGBind.y, 6))
    })
  }


  calcagb_heights_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agb_localheights_oldv.csv"

  if (file.exists(calcagb_heights_file)) {
    test_that("9ci_v2. CalcAGB all plots for Chave2014 with local heights matches the results in BiomasaFP previous version to 6dp ALL VALUES", {
      oldagblocal<- read.csv(calcagb_heights_file)

      hts<-local.heights(dat, no.plot=FALSE,f5.exclude.codes = NULL )
      h.params<-hd.simplify(hts[[1]])
      #    Run the function
      result <- CalcAGB(dat, AGBFun = AGBChv14, height.data = h.params)
      resultsmatched <- merge(result, oldagblocal, by = c("PlotCode", "Census.No", "TreeID"), all = TRUE)

      cols_to_check <- c("Monocot", "PomChange", "Alive", "Snapped", "Recruit",
                         "CensusStemDied", "Dead", "D1_D", "D2_D", "D3_D", "D4_D",
                         "IsSnapped", "a_par", "b_par", "c_par", "Model", "HtF",
                         "Htd", "AGBind", "AGBDead")
      for (col in cols_to_check) {
        new_vals <- resultsmatched[[paste0(col, ".x")]]
        old_vals <- resultsmatched[[paste0(col, ".y")]]
        if (is.numeric(new_vals) && is.numeric(old_vals)) {
          new_vals <- round(new_vals, 6)
          old_vals <- round(old_vals, 6)
        } else {
          # Old values were read from CSV, so types may differ (e.g. factor vs character)
          new_vals <- as.character(new_vals)
          old_vals <- as.character(old_vals)
        }
        expect_equal(new_vals, old_vals,
                     label = paste0(col, " (new)"),
                     expected.label = paste0(col, " (old)"))
      }
    })
  }


  summaryagwp_heights_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_localheights_oldv.csv"

  if (file.exists(summaryagwp_heights_file)) {
    test_that("9cii. SummaryAGWP all plots for Chave2014 with local heights matches the AGWP.ha.yr results in BiomasaFP previous version to 6dp", {
      oldagwplocal<- read.csv(summaryagwp_heights_file)
      hts<-local.heights(dat,no.plot=FALSE, f5.exclude.codes = NULL)
      h.params<-hd.simplify(hts[[1]])
      result <- SummaryAGWP(dat, AGBEquation=AGBChv14, height.data = h.params)
      resultsmatched <- merge(result, oldagwplocal, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.year.x, 6), round(resultsmatched$AGWP.ha.year.y, 6))
    })
  }


  summaryagwp_heights_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_localheights_oldv.csv"

  if (file.exists(summaryagwp_heights_file)) {
    test_that("9cii_v2. SummaryAGWP all plots for Chave2014 with local heights matches ALL VALUES results in BiomasaFP previous version to 6dp", {
      oldagwplocal<- read.csv(summaryagwp_heights_file)
      hts<-local.heights(dat,no.plot=FALSE, f5.exclude.codes = NULL)
      h.params<-hd.simplify(hts[[1]])
      result <- SummaryAGWP(dat, AGBEquation=AGBChv14, height.data = h.params)
      merge_keys <- c("PlotCode", "Census.No")
      resultsmatched <- merge(result, oldagwplocal, by = merge_keys, all = TRUE)

      # "X" is the row index written by write.csv in the old file
      old_cols <- setdiff(names(oldagwplocal), "X")
      expect_setequal(names(result), old_cols)

      # Known NA vs 0 differences between versions, treated as equal
      na_zero_allowed <- list(
        Recruitment.stem.year = resultsmatched$PlotCode == "TGP-37",
        UnobsRecruits.ha      = resultsmatched$PlotCode == "TGP-37",
        UnobsAGWPrec.ha       = resultsmatched$PlotCode == "TGP-37",
        Recruit.ha            = resultsmatched$PlotCode == "TGP-37",
        AGWPrec.ha            = resultsmatched$PlotCode == "TGP-37",
        SurvivingStems.ha     = resultsmatched$Census.No == 1
      )

      cols_to_check <- setdiff(intersect(names(result), old_cols), merge_keys)
      for (col in cols_to_check) {
        new_vals <- resultsmatched[[paste0(col, ".x")]]
        old_vals <- resultsmatched[[paste0(col, ".y")]]
        if (is.numeric(new_vals) && is.numeric(old_vals)) {
          new_vals <- round(new_vals, 6)
          old_vals <- round(old_vals, 6)
          if (col %in% names(na_zero_allowed)) {
            rows <- na_zero_allowed[[col]]
            new_vals[rows & is.na(new_vals)] <- 0
            old_vals[rows & is.na(old_vals)] <- 0
          }
        } else {
          new_vals <- as.character(new_vals)
          old_vals <- as.character(old_vals)
        }
        expect_equal(new_vals, old_vals,
                     label = paste0(col, " (new)"),
                     expected.label = paste0(col, " (old)"))
      }
    })
  }


  #### repeat test comparisons for all other versions of SummaryAGWP (they have different census interval correction)

  ## SummaryAGWP2

### UNABLE TO INCLUDE THIS TEST YET AS TEST DATA CONTAINS SOME DEAD STEMS IN c1 SO SUMMARYAGWP2 DOESN'T WORK IN OLD OR NEW VERSION OF THE PACKAGE. ASK MS IF NEEDS A FIX.
  #summaryagwp2_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp2_oldv.csv"

 # if (file.exists(summaryagwp_file)) {
 #   test_that("9di. SummaryAGWP2 all plots for Chave2014 matches the AGWP.ha.year results in BiomasaFP previous version to 6dp", {
#      oldagwp <- read.csv(summaryagwp2_file)
 #     result <- SummaryAGWP2(dat, AGBEquation=AGBChv14)
#      resultsmatched <- merge(result, oldagwp, by = c("PlotCode", "Census.No"), all = TRUE)
#      expect_equal(round(resultsmatched$AGWP.ha.year.x, 6), round(resultsmatched$AGWP.ha.year.y, 6))
#    })
 # }



#  summaryagwp2_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp2_old.csv" # this doesn't include TGP-37 which has 0 recruits (recruits now handled differently to before). CONSIDER writing a test to test this??

#  if (file.exists(summaryagwp_file)) {
#    test_that("9bii. SummaryAGWP2 all plots for Chave2014 matches ALL VALUES results in BiomasaFP previous version to 6dp", {
#      oldagwp <- read.csv(summaryagwp2_file)
#      result <- SummaryAGWP2(dat, AGBEquation=AGBChv14)
#      merge_keys <- c("PlotCode", "Census.No")
#      resultsmatched <- merge(result, oldagwp, by = merge_keys, all = TRUE)

 #     # "X" is the row index written by write.csv in the old file
 #     old_cols <- setdiff(names(oldagwp), "X")
#      expect_setequal(names(result), old_cols)

 ##     cols_to_check <- setdiff(intersect(names(result), old_cols), merge_keys)
#      first_census <- resultsmatched$Census.No == 1
#      for (col in cols_to_check) {
#        new_vals <- resultsmatched[[paste0(col, ".x")]]
#        old_vals <- resultsmatched[[paste0(col, ".y")]]
#        if (is.numeric(new_vals) && is.numeric(old_vals)) {
#          new_vals <- round(new_vals, 6)
#          old_vals <- round(old_vals, 6)
          # In census 1, the versions differ in using NA vs 0 for surviving stems; treat these as equal for the purpose of this test
 #         if (col == "SurvivingStems.ha") {
#            new_vals[first_census & is.na(new_vals)] <- 0
#            old_vals[first_census & is.na(old_vals)] <- 0
#          }
#        } else {
 #         new_vals <- as.character(new_vals)
 #         old_vals <- as.character(old_vals)
 #       }
 #       expect_equal(new_vals, old_vals,
 #                    label = paste0(col, " (new)"),
 #                    expected.label = paste0(col, " (old)"))
 #     }
 #   })
#  }


  ### summaryagwp2 with local heights



  ## SummaryAGWP_Kohyama

  summaryagwpkohyama_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_koh_oldv.csv"

  if (file.exists(summaryagwpkohyama_file)) {
    test_that("9di. SummaryAGWP_Kohyama all plots for Chave2014 matches the AGWP.ha.yr and AGBMort.ha.yr results in BiomasaFP previous version to 6dp", {
      oldagwp <- read.csv(summaryagwpkohyama_file)
      result <- SummaryAGWP_Kohyama(dat, AGBEquation=AGBChv14)
      resultsmatched <- merge(result, oldagwp, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.yr.x, 6), round(resultsmatched$AGWP.ha.yr.y, 6))
      expect_equal(round(resultsmatched$AGBMort.ha.yr.x, 6), round(resultsmatched$AGBMort.ha.yr.y, 6))
    })
  }

  # with local heights

  summaryagwpkohyamalocal_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_kohlocal_oldv.csv"

  if (file.exists(summaryagwpkohyamalocal_file)) {
    test_that("9dii. SummaryAGWP_Kohyama all plots with local heights for Chave2014 matches the AGWP.ha.yr and AGBMort.ha.yr results in BiomasaFP previous version to 6dp", {
      oldagwpkohlocal <- read.csv(summaryagwpkohyamalocal_file)
      hts<-local.heights(dat, no.plot=FALSE, f5.exclude.codes = NULL)
      h.params<-hd.simplify(hts[[1]])
      result <- SummaryAGWP_Kohyama(dat, AGBEquation=AGBChv14, height.data = h.params)
      resultsmatched <- merge(result, oldagwpkohlocal, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.yr.x, 6), round(resultsmatched$AGWP.ha.yr.y, 6))
      expect_equal(round(resultsmatched$AGBMort.ha.yr.x, 6), round(resultsmatched$AGBMort.ha.yr.y, 6))
    })
  }






  ## SummaryAGWP_Kohyama2

  summaryagwpkohyama2_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_koh2_oldv.csv"

  if (file.exists(summaryagwpkohyama2_file)) {
    test_that("9ei. SummaryAGWP_Kohyama2 all plots for Chave2014 matches ALL VALUES results in BiomasaFP previous version to 6dp", {
      oldagwpkoh2 <- read.csv(summaryagwpkohyama2_file)
      result <- SummaryAGWP_Kohyama2(dat, AGBEquation=AGBChv14)
      resultsmatched <- merge(result, oldagwpkoh2, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.yr.x, 6), round(resultsmatched$AGWP.ha.yr.y, 6))
      expect_equal(round(resultsmatched$AGBMort.ha.yr.x, 6), round(resultsmatched$AGBMort.ha.yr.y, 6))
      expect_equal(round(resultsmatched$StemRec.x, 6), round(resultsmatched$StemRec.y, 6))
      expect_equal(round(resultsmatched$StemMort.x, 6), round(resultsmatched$StemMort.y, 6))
      expect_equal(round(resultsmatched$AGB.ha.x, 6), round(resultsmatched$AGB.ha.y, 6))
      expect_equal(round(resultsmatched$Stems.ha.x, 6), round(resultsmatched$Stems.ha.y, 6))
    })
  }


# with local heights

  summaryagwpkohyama2local_file<- "C:/Users/georg/OneDrive - University of Leeds/FPTeam_Research/Martin_Sullivan_R/BiomasaFP_devel_workings/oldversion_ofpackage/agwp_koh2local_oldv.csv"

  if (file.exists(summaryagwpkohyama2local_file)) {
    test_that("9eii. SummaryAGWP_Kohyama2 all plots with local heights for Chave2014 matches ALL VALUES results in BiomasaFP previous version to 6dp", {
      oldagwpkoh2local <- read.csv(summaryagwpkohyama2local_file)
      hts<-local.heights(dat, no.plot=FALSE, f5.exclude.codes = NULL)
      h.params<-hd.simplify(hts[[1]])
      result <- SummaryAGWP_Kohyama2(dat, AGBEquation=AGBChv14, height.data=h.params)
      resultsmatched <- merge(result, oldagwpkoh2local, by = c("PlotCode", "Census.No"), all = TRUE)
      expect_equal(round(resultsmatched$AGWP.ha.yr.x, 6), round(resultsmatched$AGWP.ha.yr.y, 6))
      expect_equal(round(resultsmatched$AGBMort.ha.yr.x, 6), round(resultsmatched$AGBMort.ha.yr.y, 6))
      expect_equal(round(resultsmatched$StemRec.x, 6), round(resultsmatched$StemRec.y, 6))
      expect_equal(round(resultsmatched$StemMort.x, 6), round(resultsmatched$StemMort.y, 6))
      expect_equal(round(resultsmatched$AGB.ha.x, 6), round(resultsmatched$AGB.ha.y, 6))
      expect_equal(round(resultsmatched$Stems.ha.x, 6), round(resultsmatched$Stems.ha.y, 6))
    })
  }




} # end of data-dependent tests block


