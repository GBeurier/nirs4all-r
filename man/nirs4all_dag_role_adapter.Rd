\name{nirs4all_dag_role_adapter}
\alias{nirs4all_dag_role_adapter}
\title{Prepare a native Methods multimodal DAG process adapter}
\usage{
nirs4all_dag_role_adapter(sources, operators, controller_manifest,
  trusted_manifest, targets = NULL, target_names = "y", allow_fit = FALSE,
  workdir = tempfile("nirs4all-role-adapter-"), classification = NULL,
  fit_inputs = list())
}
\arguments{
\item{sources}{Named list of numeric source tables, each with a finite matrix
\code{X}, explicit unique \code{sample_ids}, and optional ordered
\code{feature_names}. Column names are used when present; otherwise names are
zero-based positional strings. Each source may have an independent row order.
Optional \code{wavelengths} and \code{feature_groups} follow column order.
Explicit numeric feature headers can supply wavelengths.}
\item{operators}{Named map of model node IDs to their current compiled native
operators: \code{n4m:<method-id>} or \code{N4mRolePipeline} recipes.}
\item{controller_manifest}{Native DAG-ML model manifest for
\code{controller:methods.r.regression}, version \code{1.0.0}.
For an independent regression worker, append \code{:name} and supply only
the node \code{model:r:name}. Names match \code{[a-z][a-z0-9_]*} in full.
A name identifies a controller, never an executable or library path.}
\item{trusted_manifest}{Independently trusted current installed manifest.
Must equal \code{controller_manifest}; a package cannot supply its own trust.}
\item{targets}{Optional table with numeric \code{values} and explicit unique
\code{sample_ids}. Values is a vector or samples-by-targets matrix.}
\item{target_names}{Unique ordered response names.}
\item{allow_fit}{Explicitly allow FIT_CV/REFIT; defaults to FALSE. A replay
adapter must receive no target values.}
\item{workdir}{New or empty local directory for the adapter config and launcher.}
\item{classification}{Optional classification declaration: a list with
\code{class_labels}, the ordered class vocabulary (class id \code{i} names
\code{class_labels[i + 1]}), and \code{prediction_ports}, the auxiliary
prediction ports of the DSL model step (\code{"probabilities"},
\code{"decision_scores"}). The terminal Methods step must then be a
classifier and targets one column of those integral class ids. Without it the
controller accepts regressors only.}
\item{fit_inputs}{Optional named fit operands. \code{groups}, \code{fold_ids},
\code{sample_weight} and \code{external_parameter} each take a list with
\code{sample_ids} and \code{values}. \code{X_target} takes a list with
\code{source} naming a paired numeric source, with an optional vector of
\code{sample_ids} selecting an independent reference partition.}
}
\value{List with executable \code{adapter}, \code{manifest}, \code{workdir}
and \code{audit_path} containing lifecycle metadata.}
\description{Prepares a persistent JSONL Methods regression controller for an
existing native DAG-ML plan with named numeric sources and native upstream
OOF inputs. Native Methods owns fitting, prediction and opaque N4ME state.
DAG-ML owns signing, folds, OOF construction, selection, refit and replay.}
\details{Use the executable with native DAG-ML process wrappers. Validate
training/replay signatures, plans, complete artifact coverage and signed
controller manifests against independently trusted current manifests in
native DAG-ML before invoking callbacks. This adapter does not implement
canonical fingerprints, search spaces or a scheduler.

The RAW codec is \code{dagml.methods.regression.v1}, with plugin
\code{dagml.methods.r.regression}, version \code{1.0.0}. It preserves the
ordered native recipe and requires one N4ME state per declared step. Export
refuses retained training rows. Hydration verifies artifact identity, hashes,
size and relative URI; prediction verifies the full effective current recipe
and independently resolved ordered feature names. Native pointers are
released on success, worker close and failure, using the upstream n4m R
finalizer. Only locally trusted RDS configs are read.

A declared classification fits the Methods classifier on the class ids and
requires its fitted classes to be exactly \code{0..k-1}. Predictions carry the
Methods class ids on the scored \code{oof} port and, for each declared
auxiliary port, one Methods column per class id named
\code{<target>:<label>} in vocabulary order. Class ids are never re-encoded.
The RAW wrapper is then \code{dagml.methods.classification.v1}: the regression
fields plus the ordered \code{class_labels}, which hydration requires to
equal the declared vocabulary. A PREDICT view that lists no rows selects every
row of its named source, in source order.

During FIT_CV and REFIT, the Methods manifest determines which operands
reach each fit. Row tables and paired references are projected in fit sample
order. Independent references must be disjoint from fit and evaluation rows
and align with the fitted feature columns. Block sizes come from the joined
feature widths when multiple blocks are present. The DAG node's
\code{fit_inputs_v1} parameter can explicitly set block sizes or feature
groups. DAG sample-weight influence requires a Methods step declaring
\code{sample_weight} and weights keyed to the exact fit sample IDs.

A meta-model fits on validation OOF columns joined by sample ID. FIT_CV
uses a separate outer validation stream and may also score a disjoint test
cohort from matching \code{:test} columns. In REFIT the \code{:refit}
columns retain the upstream test or final partition. Test rows never
enter the fit. Prediction inputs with missing-feature masks are unsupported.

The numeric profile requires a POSIX shell. It excludes raw N-D encoders,
generated-view consumption attestations, custom losses, residual targets,
and fit influence other than uniform rows or
per-sample weights.}
