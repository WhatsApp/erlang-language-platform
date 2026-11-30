/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

//! Physical range purposes after token emission.

/// Distinguishes display, exact correspondence and safe substitution after emission.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SourceRangePurpose {
    Display,
    Exact,
    Substitutable,
}
