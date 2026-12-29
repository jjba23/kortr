// kortr -- a map-first grand strategy engine
//
// SPDX-License-Identifier: MIT
// Copyright © 2026 Josep Bigorra <jjbigorra@gmail.com>

use std::env;
use std::process::Command;

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed=PKG_CONFIG_PATH");
    println!("cargo:rerun-if-env-changed=GUILE_CONFIG");

    // Guile has no Rust crate that follows this project's ABI.  The reviewed
    // declarations live in src/script/sys.rs.  Prefer pkg-config, as the other
    // Kortr-era tools do, but accept guile-config when Guile's .pc file is not
    // on pkg-config's default search path (a Guix profile often needs that).
    if pkg_config::Config::new()
        .atleast_version("3.0")
        .probe("guile-3.0")
        .is_ok()
    {
        return;
    }

    probe_with_guile_config().unwrap_or_else(|message| {
        panic!(
            "kortr needs GNU Guile 3.0 development files (guile-3.0.pc or guile-config): {message}"
        )
    });
}

fn probe_with_guile_config() -> Result<(), String> {
    let guile_config = env::var_os("GUILE_CONFIG").unwrap_or_else(|| "guile-config".into());

    let version = guile_config_version(&guile_config)?;
    if version < (3, 0) {
        return Err(format!(
            "guile-config reports Guile {}.{}; GNU Guile 3.0 or newer is required",
            version.0, version.1
        ));
    }

    for (command_name, query) in [("compile", "compile"), ("link", "link")] {
        let output = Command::new(&guile_config)
            .arg(query)
            .output()
            .map_err(|error| format!("could not run {command_name}: {error}"))?;

        if !output.status.success() {
            return Err(format!(
                "guile-config {query} failed: {}",
                String::from_utf8_lossy(&output.stderr).trim()
            ));
        }

        let stdout = String::from_utf8(output.stdout)
            .map_err(|_| format!("guile-config {query} printed non-UTF-8 flags"))?;

        for flag in stdout.split_whitespace() {
            if let Some(path) = flag.strip_prefix("-I") {
                println!("cargo:include={path}");
            } else if let Some(path) = flag.strip_prefix("-L") {
                println!("cargo:rustc-link-search=native={path}");
            } else if let Some(library) = flag.strip_prefix("-l") {
                println!("cargo:rustc-link-lib={library}");
            } else if flag.starts_with('-') {
                // Cargo passes these to the final linker.  Guile 3.0's
                // guile-config currently prints only -I, -L and -l flags.
                println!("cargo:rustc-link-arg={flag}");
            }
        }
    }

    Ok(())
}

/// Ask guile-config which Guile it belongs to.  The pkg-config branch checks
/// the version through `guile-3.0.pc`; this fallback must not accept a Guile
/// 2.x that happens to be first on PATH, because the C ABI differs.
fn guile_config_version(guile_config: &std::ffi::OsStr) -> Result<(u32, u32), String> {
    let output = Command::new(guile_config)
        .arg("--version")
        .output()
        .map_err(|error| format!("could not run guile-config --version: {error}"))?;

    if !output.status.success() {
        return Err(format!(
            "guile-config --version failed: {}",
            String::from_utf8_lossy(&output.stderr).trim()
        ));
    }

    // Guile 3.0's guile-config prints its version line to stderr, so read
    // both streams (and ignore the locale warning on stderr).
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let combined = format!("{stdout}\n{stderr}");
    let raw_version = combined
        .split_whitespace()
        .find(|token| {
            token
                .chars()
                .next()
                .is_some_and(|first| first.is_ascii_digit())
                && token.contains('.')
        })
        .ok_or_else(|| {
            format!(
                "could not read a version from guile-config --version: {}",
                combined.trim()
            )
        })?;

    let mut parts = raw_version.split('.');
    let major = parts
        .next()
        .and_then(|part| part.parse::<u32>().ok())
        .ok_or_else(|| format!("invalid Guile version `{raw_version}`"))?;
    let minor = parts
        .next()
        .and_then(|part| part.parse::<u32>().ok())
        .ok_or_else(|| format!("invalid Guile version `{raw_version}`"))?;

    Ok((major, minor))
}
