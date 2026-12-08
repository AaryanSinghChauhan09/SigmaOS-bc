//! sigmaos-dc — desk calculator (dc stack language).

use sigmaos_bc::dc::Dc;
use std::env;
use std::fs;
use std::io::{self, Read, Write};
use std::process::ExitCode;

fn usage() -> ! {
    eprintln!("usage: sigmaos-dc [file ...]\n       echo 'expr' | sigmaos-dc");
    std::process::exit(2);
}

fn main() -> ExitCode {
    let mut files = Vec::new();
    for a in env::args().skip(1) {
        match a.as_str() {
            "-h" | "--help" => usage(),
            "-v" | "--version" => {
                println!("sigmaos-dc 0.1.0");
                return ExitCode::SUCCESS;
            }
            s if s.starts_with('-') => {
                eprintln!("sigmaos-dc: unknown option {s}");
                usage();
            }
            s => files.push(s.to_string()),
        }
    }
    let mut dc = Dc::new();
    let result = if files.is_empty() {
        let mut src = String::new();
        if io::stdin().read_to_string(&mut src).is_err() {
            return ExitCode::FAILURE;
        }
        dc.exec(&src)
    } else {
        let mut r = Ok(());
        for f in &files {
            match fs::read_to_string(f) {
                Ok(src) => {
                    if let Err(e) = dc.exec(&src) {
                        r = Err(e);
                        break;
                    }
                }
                Err(e) => {
                    eprintln!("sigmaos-dc: {f}: {e}");
                    r = Err(sigmaos_bc::dc::DcError::Parse("file error".into()));
                    break;
                }
            }
        }
        r
    };
    print!("{}", dc.out);
    let _ = io::stdout().flush();
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("sigmaos-dc: {e}");
            ExitCode::FAILURE
        }
    }
}
