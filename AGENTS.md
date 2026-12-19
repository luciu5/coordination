# Working in coordination

Routine implementation may be performed directly on `main`, the maintained default branch. The `refactor` migration is integrated; do not recreate that branch. Start any necessary isolated task branch from `main`.

Preserve uncommitted local changes and unrelated branches or worktrees.

Coordination conduct models reuse antitrust structural models and common counterfactual machinery.

Test economic behavior and cross-package integration where relevant. Run proportionate checks and report what actually ran; distinguish ordinary checks from extended statistical validation.

## Release certification

Maintainers can select **Release certification** in the workflow and supply the
full 40-character SHA of the antitrust candidate. The workflow verifies the
selected source and records the requested and resolved revisions.

## oligopod dependency versioning

- When a change to `antitrust` affects its public interface or behavior that
  downstream packages rely on, increment its development version in
  `DESCRIPTION` in the same commit. Reusing a version can cause R-universe
  to install a stale binary that still satisfies the version requirement.
- For each affected package, set the minimum `antitrust` version in
  `DESCRIPTION` to the first version that provides the required behavior.
  Keep applicable `Remotes`, installer requirements, and QA pins aligned
  with the tested dependency revisions.
- Before interpreting integration failures, verify the installed version,
  library path, and source revision or build provenance. Rebuild stale
  dependencies and rerun the affected checks before changing model code
  or test tolerances.
