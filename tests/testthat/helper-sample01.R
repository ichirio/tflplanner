# The tests are written on SAMPLE-01 (inst/sample/SAMPLE-01), a fixture.  A
# user is given the finished sample study of the AI sample instead
# (create_sample_study(), inst/sample/DMY-001-SAMPLE): there the sample's
# ids are 14.1.1, 14.3.1.1 ... and not T-14-1-1 ....
#
# In the tests `create_sample_study()` is this one -- a name here comes before
# the package's -- so that every test file that asks for the sample gets
# SAMPLE-01, as before.  The tests of the user's sample call it as
# `tflplanner::create_sample_study()`.
create_sample_study <- function(...) .create_sample01(...)
