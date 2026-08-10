## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release which wraps the existing C++ library REAPER
(https://github.com/google/REAPER). The original source code is shipped in 
`src/`. I've left out source code relating only to file IO, and made some
minimal patches to the source. This pertains to writing diagnostic messages
and warnings with `REprintf()` and `Rprintf()` instead of using `stdout` and
`stderr`. I have also made patches to capture various internally used measures
in R instead of writing them to disk. There will not be a major maintenance 
burden associated with these patches, as the REAPER library is not being
actively developed. I've clarified in the headers of relevant source files
that I've made patches, but otherwise kept the information as is.
* In reponse to previous feedback, I've clarified the authorship and copyrights
of the vendored C++ code in `Authors@R` (adding David Talkin who wrote the
original code as `ctb`, and added Google Inc. as `cph`). This follows the
information in the headers of the vendored source files. 
* I've also changed some instances of `\dontrun{}` to `\donttest{}` in examples, 
and changed the title of the package to avoid redundancy. Finally I've
added a reference to the original source library in the `DESCRIPTION`.
* The Windows pre-check reports a NOTE during "checking compiled code" due to cc 
not being found on PATH. The package builds successfully though and I cannot
reproduce this note locally.
