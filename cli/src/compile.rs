use std::error::Error;
use std::time::{Duration, Instant};

use typst::diag::Warned;
use typst_bundle::{Bundle, BundleOptions, VirtualFs};
use typst_kit::diagnostics::termcolor::NoColor;
use typst_kit::diagnostics::{self, DiagnosticFormat};

use crate::world::SiteWorld;

const HIDDEN_WARNINGS: [&str; 2] = [
    "bundle export is experimental",
    "overline was ignored during MathML export",
];

pub struct TypstReport {
    pub duration: Duration,
    pub diagnostics: String,
    /// The number of files in the site.
    pub result: Result<usize, ()>,
}

pub fn compile(world: &SiteWorld) -> Result<(TypstReport, Option<VirtualFs>), Box<dyn Error>> {
    let start = Instant::now();
    let Warned { output, warnings } = typst::compile::<Bundle>(world);
    let result = output.and_then(|bundle| typst_bundle::export(&bundle, &BundleOptions::default()));
    let duration = start.elapsed();

    // Formatting the diagnostics requires a reference to the `World` which
    // holds the file contents. We do it here to avoid needing to pass `World` to the
    // report renderer.
    let errors = result.as_ref().err().into_iter().flatten();
    let warnings = warnings
        .iter()
        .filter(|warning| !HIDDEN_WARNINGS.contains(&warning.message.as_str()));
    let mut writer = NoColor::new(Vec::new());
    diagnostics::emit(
        &mut writer,
        world,
        errors.chain(warnings),
        DiagnosticFormat::Human,
    )?;
    let files = result.ok();
    let report = TypstReport {
        duration,
        diagnostics: String::from_utf8(writer.into_inner())?,
        result: files.as_ref().map(|files| files.len()).ok_or(()),
    };
    Ok((report, files))
}
