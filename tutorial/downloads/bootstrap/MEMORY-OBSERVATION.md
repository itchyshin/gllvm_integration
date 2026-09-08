# Bounded memory observation

On 2026-09-07, the repaired five-replicate smoke pipeline was run locally as
one R process under `/usr/bin/time -l`:

```sh
/usr/bin/time -l Rscript analysis/21_bootstrap_uncertainty.R --smoke
```

The smoke passed (`BOOTSTRAP_PIPELINE_PASS`, `BOOTSTRAP_SMOKE_PASS`). The
wrapper recorded a maximum resident set size of 679,526,400 bytes and a peak
memory footprint of 660,997,200 bytes. The raw wrapper receipt is
`memory-wrapper-time-unsandboxed.txt`.

This is a bounded one-process observation, not a guarantee of the memory use
of every refit. Campaign planning therefore reserves 1.25 GiB per
single-threaded worker, including headroom. The reviewed 32-worker primary
phase reserves 40 GiB before system overhead; the launcher also requires an
8 GiB available-memory reserve at its live Totoro capacity gate. The campaign
remains subject to separate user approval and that live capacity check.
