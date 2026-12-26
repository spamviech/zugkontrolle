//! Build-Script für zugkontrolle-lizenzen: Übergabe des Build-Targets.

use std::{env, error::Error, fs, path::PathBuf};

use cargo_metadata::{Metadata, MetadataCommand};

fn main() -> Result<(), Box<dyn Error>> {
    // TARGET belongs to this crate, unlike the host target of the proc-macro crate.
    let target = env::var("TARGET")?;
    let ausgabe =
        PathBuf::from(env::var_os("OUT_DIR").ok_or("OUT_DIR fehlt")?).join("target_lizenzen.rs");
    fs::write(
        ausgabe,
        format!("zugkontrolle_lizenzen_macros::target_crate_lizenzen!({target:?})"),
    )?;
    println!("cargo::rerun-if-env-changed=TARGET");
    // Make the current workspace root available in normal modules.
    let workspace_root = match MetadataCommand::new().exec() {
        Ok(Metadata {
            workspace_root,
            packages: _,
            workspace_members: _,
            workspace_default_members: _,
            resolve: _,
            target_directory: _,
            build_directory: _,
            workspace_metadata: _,
            ..
        }) => String::from(workspace_root),
        Err(error) => {
            println!("cargo::warning=Error reading workspace_root metadata entry:\n{error}");
            let mut workspace_root = String::from(env!("CARGO_MANIFEST_DIR"));
            workspace_root.push_str("/..");
            workspace_root
        },
    };
    println!("cargo::rustc-env=zugkontrolle_workspace_root={workspace_root}");
    println!("cargo::rerun-if-changed=Cargo.toml");
    println!("cargo::rerun-if-changed={workspace_root}/Cargo.toml");
    Ok(())
}
