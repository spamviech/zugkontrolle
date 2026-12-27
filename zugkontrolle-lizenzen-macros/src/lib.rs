//! Parse den output von `cargo metadata` um die crates für das aktuelle `TARGET` zu erhalten
//! und erzeuge eine Map mit den zugehörigen Lizenzen, eingebunden über [`include_str!`].

#[cfg(not(feature = "dummy-licenses"))]
use std::{collections::BTreeMap, path::Path};

#[cfg(feature = "dummy-licenses")]
use cargo_metadata as _;
#[cfg(not(feature = "dummy-licenses"))]
use cargo_metadata::{MetadataCommand, Package, PackageName};
use proc_macro2::TokenStream;
use quote::quote;

/// Verwendete crates für das `target`.
#[cfg(not(feature = "dummy-licenses"))]
fn verwendete_crates(target: String) -> Result<Vec<Package>, String> {
    let metadata_res = MetadataCommand::new()
        .other_options([String::from("--filter-platform"), target, String::from("--all-features")])
        .exec();
    let metadata = match metadata_res {
        Ok(metadata) => metadata,
        Err(fehler) => {
            let fehlermeldung = fehler.to_string();
            return Err(fehlermeldung);
        },
    };
    Ok(metadata.packages)
}

/// Lizenz-Dateien, die keinen Standard-Dateipfad verwenden.
#[cfg(not(feature = "dummy-licenses"))]
fn lizenz_dateien() -> BTreeMap<&'static str, &'static str> {
    // TODO automatisches ausführen von fetch_licenses.py über std::process::Command
    // alternative direkt in rust, z.B. mit dependency
    // cargo-lock = "8.0.1"
    // Nachteil: fetch dauert eine Weile

    [
        ("SourceSerif4-Regular", "../../../fonts/source-serif/LICENSE.md"),
        ("Bootstrap Icons", "../../../fonts/bootstrap-icons/LICENSE"),
        ("iced_fonts_macros", "../iced_fonts-0.3.0/license"),
    ]
    .into_iter()
    .collect()
}

/// [`crate::target_crate_lizenzen`].
#[cfg(not(feature = "dummy-licenses"))]
fn target_crate_lizenzen_impl(target: &str) -> (TokenStream, Vec<String>) {
    let verwendete_crates = match verwendete_crates(String::from(target)) {
        Ok(crates) => crates,
        Err(fehlermeldung) => return (quote!([]), vec![fehlermeldung]),
    };
    let target_crates =
        verwendete_crates.into_iter().map(|package| (package.name, package.version.to_string()));
    let dependencies = [
        (PackageName::new(String::from("SourceSerif4-Regular")), String::from("4.005R")),
        (PackageName::new(String::from("Bootstrap Icons")), String::from("v1.13.1")),
    ]
    .into_iter()
    .chain(target_crates);

    let lizenz_dateien = lizenz_dateien();
    let standard_lizenz_pfade: Vec<_> = [
        "LICENSE",
        "LICENSE-MIT",
        "LICENSE_MIT",
        "LICENSE.MIT",
        "LICENSE-APACHE",
        "LICENSE_APACHE",
        "LICENSE.APACHE",
        "COPYING",
        "license",
        "license-mit",
        "license-apache",
        "copying",
        "AUTHORS",
    ]
    .into_iter()
    .flat_map(|pfad| {
        [
            String::from(pfad),
            format!("{pfad}.txt"),
            format!("{pfad}.md"),
            format!("{pfad}-GITHUB"),
            format!("{pfad}-GITHUB.txt"),
        ]
    })
    .collect();
    let mut namen = Vec::new();
    let mut versionen = Vec::new();
    let mut lizenz_pfade = Vec::new();
    let mut fehlermeldungen = Vec::new();
    for (name, version) in dependencies {
        if name.starts_with("zugkontrolle") {
            continue;
        }
        let crate_pfad = env!("CARGO_MANIFEST_DIR");
        let ordner_pfad = format!("{crate_pfad}/lizenzen/{name}-{version}");
        let standard_lizenz_pfad = standard_lizenz_pfade
            .iter()
            .find(|pfad| Path::new(&format!("{ordner_pfad}/{pfad}")).is_file());
        let Some(pfad) = lizenz_dateien
            .get(name.as_ref())
            .copied()
            .or(standard_lizenz_pfad.as_ref().map(|string| string.as_str()))
        else {
            let fehlermeldung = format!(
                "Lizenz-Datei für {name}-{version} nicht im Ordner \"{ordner_pfad}\" gefunden!"
            );
            fehlermeldungen.push(fehlermeldung);
            continue;
        };
        let lizenz_pfad = format!("{ordner_pfad}/{pfad}");
        if Path::new(&lizenz_pfad).is_file() {
            namen.push(String::from(name.as_ref()));
            versionen.push(version);
            lizenz_pfade.push(lizenz_pfad);
        } else {
            let fehlermeldung = format!(
                "Lizenz-Datei für {name}-{version} nicht im Pfad  \"{lizenz_pfad}\" gefunden!"
            );
            fehlermeldungen.push(fehlermeldung);
        }
    }
    let token_stream = quote! {
        &[#((#namen, #versionen, include_str!{#lizenz_pfade})),*]
    };
    (token_stream, fehlermeldungen)
}

/// Anzeige einer Fehlermeldung, je nach feature als [`compile_error`] oder `#[deprecated]` struct
/// usage.
fn quote_fehlermeldung(fehlermeldung: &str) -> TokenStream {
    #[cfg(not(feature = "allow-missing"))]
    return quote! {{
        compile_error!(#fehlermeldung);
    }};
    // Use #[deprecated = "message"] to trigger a warning.
    // https://internals.rust-lang.org/t/pre-rfc-add-compile-warning-macro/9370/7
    #[cfg(feature = "allow-missing")]
    return quote! {{
        #[deprecated = #fehlermeldung]
        struct compile_warning;
        #[expect(dead_code)]
        #[warn(deprecated)]
        fn trigger_warning () { compile_warning; }
    }};
}

/// Parse das vom Build-Script des aufrufenden Crates übergebene Target.
fn target_crate_lizenzen_oder_compile_error(input: TokenStream) -> TokenStream {
    match syn::parse2::<syn::LitStr>(input) {
        Ok(target) => target_crate_lizenzen_für_target(&target.value()),
        Err(fehler) => {
            let meldung = quote_fehlermeldung(&format!("Expected a target string: {fehler}"));
            quote! {{ #meldung &[] }}
        },
    }
}

/// Erzeuge Platzhalter-Lizenzen für das angeforderte Target.
#[cfg(feature = "dummy-licenses")]
fn target_crate_lizenzen_für_target(target: &str) -> TokenStream {
    if target == "dummy" {
        return quote! { &[] };
    }
    let dummy_lizenz = "Lorem ipsum dolor sit amet, consectetur adipiscing elit  …";
    let namen = ["dummy-a", "dummy-b", "dummy-c"];
    let versionen = ["0.4", "1.7.abc", "-a73~"];
    quote! { &[#((#namen, #versionen, #dummy_lizenz)),*] }
}

/// Erzeuge Lizenzen nur für das angeforderte Target.
#[cfg(not(feature = "dummy-licenses"))]
fn target_crate_lizenzen_für_target(target: &str) -> TokenStream {
    let (crate_lizenzen, fehlermeldungen) = target_crate_lizenzen_impl(target);
    let quoted = fehlermeldungen.iter().map(String::as_str).map(quote_fehlermeldung);
    quote! {{ #(#quoted)* #crate_lizenzen }}
}

#[proc_macro]
/// Parse `cargo metadata` um verwendete crates für das verwendete target zu erhalten
/// und füge die Lizenz hinzu.
///
/// Das Target wird als String-Literal vom Build-Script des aufrufenden Crates übergeben.
pub fn target_crate_lizenzen(input: proc_macro::TokenStream) -> proc_macro::TokenStream {
    target_crate_lizenzen_oder_compile_error(input.into()).into()
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn ungültiges_target_wird_abgelehnt() {
        let output = target_crate_lizenzen_oder_compile_error(quote!(123));
        assert!(output.to_string().contains("Expected a target string"));
    }

    #[cfg(not(feature = "dummy-licenses"))]
    #[test]
    fn lizenzen_entsprechen_dem_übergebenen_target() {
        let linux = target_crate_lizenzen_oder_compile_error(quote!("x86_64-unknown-linux-gnu"))
            .to_string();
        let windows =
            target_crate_lizenzen_oder_compile_error(quote!("x86_64-pc-windows-gnu")).to_string();
        assert!(linux.contains("x11-dl"));
        assert!(!windows.contains("x11-dl"));
        assert!(windows.contains("windows-0."));
    }

    #[cfg(feature = "dummy-licenses")]
    #[test]
    fn dummy_lizenzen_berücksichtigen_das_target() {
        let normal = target_crate_lizenzen_oder_compile_error(quote!("x86_64-unknown-linux-gnu"));
        let dummy = target_crate_lizenzen_oder_compile_error(quote!("dummy"));
        assert!(normal.to_string().contains("dummy-a"));
        assert!(!dummy.to_string().contains("dummy-a"));
    }
}
