/*
 * Copyright (c) Meta Platforms, Inc. and affiliates.
 *
 * This source code is dual-licensed under either the MIT license found in the
 * LICENSE-MIT file in the root directory of this source tree or the Apache
 * License, Version 2.0 found in the LICENSE-APACHE file in the root directory
 * of this source tree. You may select, at your option, one of the
 * above-listed licenses.
 */

use std::env;
use std::fs;
use std::path::Path;
use std::path::PathBuf;
use std::process::Command;

fn main() {
    let source_directory = Path::new("../../eqwalizer/eqwalizer");
    let tools_dir = source_directory.join("tools");
    let out_dir = env::var_os("OUT_DIR").expect("OUT_DIR env var set by Cargo");
    let eqwalizer_out_dir = Path::new("../../../../../buck-out/eqwalizer/scala-3.6.4");
    let dest_path = Path::new(&out_dir).join("eqwalizer");
    let extension;
    let java;

    if let Some(path) = env::var_os("ELP_EQWALIZER_PATH") {
        java = "java".into();
        let from = Path::new(&path);
        extension = from
            .extension()
            .unwrap_or_default()
            .to_str()
            .expect("valid UTF-8 path")
            .to_string();
        fs::copy(from, &dest_path).expect("Copying precompiled eqwalizer failed");
    } else {
        let jar = build_jar(source_directory, eqwalizer_out_dir);

        if env::var("OPT_LEVEL").unwrap_or_default() == "0" {
            extension = "jar".to_string();
            java = if env::var("CARGO_CFG_TARGET_OS").expect("CARGO_CFG_TARGET_OS set by Cargo")
                == "linux"
            {
                let graalvm_path = if env::var("CARGO_CFG_TARGET_ARCH")
                    .expect("CARGO_CFG_TARGET_ARCH set by Cargo")
                    == "aarch64"
                {
                    "graalvm-aarch64"
                } else {
                    "graalvm"
                };
                dunce::canonicalize(tools_dir.join(graalvm_path).join("bin/java"))
                    .expect("graalvm java path exists")
            } else {
                "java".into()
            };
            fs::copy(jar, &dest_path).expect("Copying fresh eqwalizer failed");
        } else {
            extension = "".to_string();
            java = "java".into();
            let image_path = build_native_image(source_directory, eqwalizer_out_dir, jar);
            fs::copy(image_path, &dest_path).expect("Copying fresh eqwalizer failed");
        }

        rerun_if_changed(source_directory.join("build.sbt"));
        rerun_if_changed(source_directory.join("src"));
    }

    println!("cargo:rustc-env=ELP_EQWALIZER_EXT={extension}");
    println!("cargo:rustc-env=ELP_EQWALIZER_JAVA={}", java.display());
    println!("cargo:rustc-env=ELP_EQWALIZER_PATH={}", dest_path.display());
    println!("cargo:rerun-if-env-changed=ELP_EQWALIZER_PATH");
}

fn build_native_image(source_directory: &Path, eqwalizer_out_dir: &Path, jar: PathBuf) -> PathBuf {
    let native_image = dunce::canonicalize(source_directory.join("./meta/native-image.sh"))
        .expect("native-image.sh path exists");
    let image_path = dunce::canonicalize(eqwalizer_out_dir)
        .expect("eqwalizer output dir exists")
        .join("eqwalizer");
    let output = Command::new(native_image)
        .current_dir(source_directory)
        .arg("-H:IncludeResources=application.conf")
        .arg("--no-server")
        .arg("--no-fallback")
        .arg("-jar")
        .arg(jar)
        .arg(&image_path)
        .output()
        .expect("failed to execute native-image");

    if !output.status.success() {
        let stdout = String::from_utf8(output.stdout).expect("valid utf8 output from native-image");
        let stderr = String::from_utf8(output.stderr).expect("valid utf8 output from native-image");
        panic!("native-image failed with stdout:\n{stdout}\n\nstderr:\n{stderr}");
    }
    image_path
}

fn build_jar(source_directory: &Path, eqwalizer_out_dir: &Path) -> PathBuf {
    // Use the sbt wrapper on linux or otherwise require sbt to be installed
    let sbt =
        dunce::canonicalize(source_directory.join("./meta/sbt.sh")).expect("sbt.sh path exists");
    let output = Command::new(sbt)
        .arg("assembly")
        .current_dir(source_directory)
        .env("EQWALIZER_USE_BUCK_OUT", "true")
        .output()
        .expect("failed to execute sbt assembly");

    if !output.status.success() {
        let stdout = String::from_utf8(output.stdout).expect("valid utf8 output from sbt assembly");
        let stderr = String::from_utf8(output.stderr).expect("valid utf8 output from sbt assembly");
        panic!("sbt assembly failed with stdout:\n{stdout}\n\nstderr:\n{stderr}");
    }

    dunce::canonicalize(eqwalizer_out_dir.join("eqwalizer.jar"))
        .expect("eqwalizer.jar exists after sbt assembly")
}

fn rerun_if_changed(path: impl AsRef<Path>) {
    println!("cargo:rerun-if-changed={}", path.as_ref().display());
}
