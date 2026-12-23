# Temporary: add the diagnostic chunk after the YAML header of every vignette.
import glob, sys

chunk = "\n```{r imugap-diag-setup, include=FALSE}\nsource(Sys.getenv(\"IMUGAP_DIAG\"))\n```\n"
for path in sorted(glob.glob(sys.argv[1] + "/*.Rmd")):
    head, yaml, body = open(path, encoding="utf-8").read().split("---\n", 2)
    open(path, "w", encoding="utf-8").write(head + "---\n" + yaml + "---\n" + chunk + body)
    print("patched", path)
