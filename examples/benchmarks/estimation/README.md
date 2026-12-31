# Native estimator comparisons

From the Rumoca checkout, run `cargo xtask verify estimator-sources OUTPUT_DIRECTORY` to fetch the two pinned Git revisions. Pass the resulting checkout paths to the native estimator replay. Repeating the command reuses matching clean checkouts. The Rust tool leaves differing existing checkouts in place and reports the mismatch.

The [revision manifest](revisions.json) is shared by the fetcher and the existing replay adapters. These independent programs retain their own licenses. An ordinary clone, Cargo dependency resolution, and the Modelica library ZIP contain neither firmware checkout. The [replay guide](../../../infra/modelica_models/tools/estimator_comparison/README.md) describes the required capture and adapter inputs. Use `cargo xtask verify estimator-manifest --help` to record source, input and result hashes for the historical qualification campaign.
