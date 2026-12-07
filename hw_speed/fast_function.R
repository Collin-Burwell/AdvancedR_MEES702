# Collin Burwell
# MEES 702 Fast Function Homework
# 2026-12-07

##Function to optimize: ccf_boot()

##Arguments:

##Output::







#General Requirements----

#Incremental Git History:  at least 4 meaningful commits documenting your workflow (e.g., baseline setup, profiling/diagnosis, optimization/parallelization, testing/final report)


# Reproducibility: All code must run cleanly in a fresh R session using relative paths (no setwd()). Include sessionInfo() at the end of your report.


# AI Use: If you use generative AI tools for brainstorming or debugging, include a brief AI_log.md (or appendix section) noting what you asked and what you had to fix or verify yourself.


# Deliverables----

#fast_function.R: A standalone, sourceable R script containing only your optimized function(s), with a standard comment header (your name, target function, and brief description of arguments/output) and clear inline comments explaining your key optimizations. Do not include extra executable test code or install.packages() calls outside the function definition.


#hw_report.qmd and rendered hw_report.html (or .pdf): A Quarto report documenting your profiling, optimization strategy, equivalence/edge-case tests, and benchmarks.


#Submission----
#Push all work to a dedicated folder (hw_speed/) in your GitHub repository and submit the repository URL (plus your rendered HTML or PDF report, if not on GitHub) on Moodle. If your repository is private, add the instructor (vlyubchich) as a collaborator.




#Grading Rubric (100%)

#10% — GitHub Workflow & Incremental Commits: Your repository's homework folder shows at least 4 meaningful, incremental commits pushed to GitHub documenting your workflow progression (e.g., baseline setup and profiling, single-core optimization, parallelization/refinement, edge-case testing and final report). Submissions uploaded as a single "final" commit will receive 0% for this criterion.

# 15% — Baseline Profiling & Bottleneck Diagnosis (profvis): Profile the original function on a heavy example using profvis. Include a screenshot or summary table of the flame graph/memory profile and explain which specific lines or operations cause the primary CPU or memory allocation bottlenecks.

#15% — Equivalence & Defensive Edge-Case Testing:
  
#Run both the original and optimized versions on an example dataset with a fixed seed (where applicable) to verify matching outputs (all.equal() or matching bootstrap distributions/CIs).


#Test at least three edge cases (e.g., NA values, very short time series/datasets, invalid argument types) and demonstrate that your function handles errors/warnings cleanly without introducing new ones (using defensive checks or tryCatch()).


#20% — Benchmarking Speed & Memory (bench::mark()): Compare the original CRAN function, an intermediate single-core optimized version (e.g., pre-allocation/vectorization), and your final version (e.g., further vectorization or parallelization via parallel, foreach/doParallel/doRNG, or future/furrr) on a heavy example. Report median runtime, itr/sec, and mem_alloc from bench::mark(). Briefly discuss any trade-offs (e.g., when parallel overhead outweighs speedup on small inputs).

#40% — Verified Performance Gains & Code Quality: When the instructor sources your R/fast_function.R and runs your benchmark, your code achieves reproducible speed/memory gains with no new errors or warnings, and features clean, readable code with helpful comments.


sessionInfo()