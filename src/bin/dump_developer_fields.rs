// Summarize the developer ("application") fields carried by a FIT file.
//
// Developer fields are how Connect IQ apps and third-party pods record data the
// FIT profile has no field for -- a Stryd pod, for instance, writes Power, Form
// Power, Air Power, Ground Time, Vertical Oscillation and Leg Spring Stiffness
// this way. Which ones are present depends entirely on what was paired to the
// watch at the time, so this prints what a given file actually holds.

use clap::{App, Arg};
use std::collections::BTreeMap;
use std::fs::File;

use fitparse::fitfile::FitFile;
use fitparse::fittypes::FitDataMessage;
use fitparse::FitMessage;

#[derive(Default)]
struct Stats {
    units: String,
    n: usize,
    n_valid: usize,
    min: f64,
    max: f64,
    sum: f64,
    first: Option<String>,
}

fn main() {
    let matches = App::new("dump_developer_fields")
        .version("0.1")
        .about("summarize developer fields present in a fit file")
        .author("djk121@gmail.com")
        .arg(
            Arg::with_name("input")
                .help("fit file to parse")
                .required(true)
                .index(1),
        )
        .arg(
            Arg::with_name("verbose")
                .help("print every developer field value, per record")
                .short("v")
                .long("verbose")
                .takes_value(false),
        )
        .get_matches();

    let fname = matches.value_of("input").unwrap();
    let verbose = matches.is_present("verbose");

    let mut f = match File::open(fname) {
        Ok(fi) => fi,
        Err(e) => {
            eprintln!("{}: {}", fname, e);
            std::process::exit(1);
        }
    };

    let mut ff = FitFile::new(32 * 1024 * 1024, false);
    if let Err(e) = ff.parse_lenient(&mut f) {
        eprintln!("{}: failed to parse: {}", fname, e);
        std::process::exit(1);
    }

    // What the file declares it will carry.
    let mut declared = vec![];
    for m in ff.iter_message_names(vec!["FieldDescription"]) {
        if let FitMessage::Data(FitDataMessage::FieldDescription(fd)) = m {
            let name = fd
                .field_name
                .get_vec()
                .ok()
                .and_then(|v| v.first().map(|s| s.to_string()))
                .unwrap_or_else(|| "<unnamed>".into());
            let units = fd
                .units
                .get_vec()
                .ok()
                .and_then(|v| v.first().map(|s| s.to_string()))
                .unwrap_or_default();
            declared.push((name, units));
        }
    }

    println!("{}", fname);
    if declared.is_empty() {
        println!("  no developer fields declared");
    } else {
        println!("  declared field descriptions ({}):", declared.len());
        for (name, units) in &declared {
            println!("    {:<24} [{}]", name, units);
        }
    }

    // What the Record messages actually carry.
    let mut stats: BTreeMap<String, Stats> = BTreeMap::new();
    let mut n_records = 0usize;
    for rec in ff.iter_message_names(vec!["Record"]) {
        if let FitMessage::Data(FitDataMessage::Record(r)) = rec {
            n_records += 1;
            for df in &r.developer_fields {
                let name = df.name().unwrap_or_else(|_| "<unnamed>".into());
                let e = stats.entry(name).or_insert_with(|| Stats {
                    min: f64::INFINITY,
                    max: f64::NEG_INFINITY,
                    ..Default::default()
                });
                if e.units.is_empty() {
                    e.units = df.units().unwrap_or_default();
                }
                e.n += 1;
                if e.first.is_none() {
                    e.first = Some(format!("{}", df.value()));
                }
                if let Some(v) = df.as_f64() {
                    e.n_valid += 1;
                    e.min = e.min.min(v);
                    e.max = e.max.max(v);
                    e.sum += v;
                }
                if verbose {
                    println!(
                        "    {:<24} {}",
                        df.name().unwrap_or_default(),
                        df.value()
                    );
                }
            }
        }
    }

    println!("  {} Record messages", n_records);
    if stats.is_empty() {
        println!("  no developer field values on Record messages");
        return;
    }
    println!(
        "  {:<24} {:<12} {:>6} {:>6} {:>10} {:>10} {:>10}",
        "field", "units", "n", "valid", "min", "mean", "max"
    );
    for (name, s) in &stats {
        if s.n_valid > 0 {
            println!(
                "  {:<24} {:<12} {:>6} {:>6} {:>10.2} {:>10.2} {:>10.2}",
                name,
                s.units,
                s.n,
                s.n_valid,
                s.min,
                s.sum / s.n_valid as f64,
                s.max
            );
        } else {
            // Non-scalar (string/byte/array) or entirely invalid.
            println!(
                "  {:<24} {:<12} {:>6} {:>6}   {}",
                name,
                s.units,
                s.n,
                s.n_valid,
                s.first.as_deref().unwrap_or("")
            );
        }
    }
}
