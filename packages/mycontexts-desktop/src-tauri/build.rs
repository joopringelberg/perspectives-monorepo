use std::{env, path::PathBuf};

fn main() {
    // Applications started from the Finder do not know where Node is installed.
    println!("cargo:rerun-if-env-changed=PATH");
    println!("cargo:rerun-if-env-changed=MYCONTEXTS_NODE");
    let node = env::var_os("MYCONTEXTS_NODE")
        .map(PathBuf::from)
        .or_else(|| {
            env::split_paths(&env::var_os("PATH")?)
                .map(|path| path.join("node"))
                .find(|path| path.is_file())
        });
    println!(
        "cargo:rustc-env=MYCONTEXTS_NODE={}",
        node.unwrap_or_default().display()
    );
    tauri_build::build()
}
