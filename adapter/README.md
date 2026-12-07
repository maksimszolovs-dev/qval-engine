# QVal Desktop R adapter

`qval_bridge.R` is the versioned infrastructure boundary between the Desktop host and QVal's statistical engine. It must not reimplement statistical formulas or scientific decision rules.

## R3 baseline

Desktop `0.1.0-dev.61` uses **single-engine routing**:

`Desktop → Engine Contract 0.3.0 → qval_bridge.R → canonical QVal Program v1.12.0 stable`

Runtime routing to `engine/reference/qval-program-v1.11.3` and `engine/candidate/qval-program-v1.12.0-dev` is forbidden. Those folders are historical QA/reference artifacts only.

The bridge intentionally sources only the canonical modules required for the requested operation; `00_packages.R` is not executed because a commercial Desktop build must provide a controlled private R runtime rather than installing packages on an end user's machine.
