//! Build-Script für zugkontrolle-lizenzen-macros.

use std::env;

use cargo_metadata::{Metadata, MetadataCommand};

fn main() {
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
}
