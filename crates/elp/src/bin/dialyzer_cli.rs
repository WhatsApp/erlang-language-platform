/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use anyhow::Result;
use elp::cli::Cli;

#[derive(Clone, Debug, clap::Args)]
pub struct DialyzeAll {}

pub fn dialyze_all(args: &DialyzeAll, cli: &mut dyn Cli) -> Result<()> {
    do_dialyze_all(args, cli)
}

pub fn do_dialyze_all(_args: &DialyzeAll, cli: &mut dyn Cli) -> Result<()> {
    cli.info(
        "Warning: elp dialyze-all is deprecated, no longer runs Dialyzer, and will be removed in a future release.",
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use elp::cli::Fake;
    use elp_ide::elp_ide_db::elp_base_db::assert_eq_expected;

    use super::*;

    #[test]
    fn dialyze_all_warns_without_stdout() {
        let mut cli = Fake::default();
        dialyze_all(&DialyzeAll {}, &mut cli).expect("deprecated subcommand should succeed");
        let (stdout, stderr) = cli.to_strings();

        assert_eq_expected!("", stdout);
        assert_eq_expected!(
            "Warning: elp dialyze-all is deprecated, no longer runs Dialyzer, and will be removed in a future release.\n",
            stderr
        );
    }
}
