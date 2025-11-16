# .Rprofile for Shiny app memory optimization
cat("Loading .Rprofile settings...\n")

options(
  # Reduce memory usage during package loading
  expressions = 5000,
  keep.source = FALSE,
  keep.source.pkgs = FALSE,
  keep.parse.data = FALSE,
  keep.parse.data.pkgs = FALSE,
  load.site.file = FALSE,
  
  # Optimize memory management
  scipen = 999
)

# Disable JIT compilation during loading (reduces memory spike)
compiler::enableJIT(0)

# Re-enable after packages load
.First <- function() {
  compiler::enableJIT(3)
  cat(".Rprofile loaded successfully\n")
}

cat(".Rprofile settings applied\n")