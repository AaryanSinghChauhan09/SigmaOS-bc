#![forbid(unsafe_code)]

//! sigmaos-bc — arbitrary-precision calculator (bc language + -l math lib).

use sigmaos_bc::bc::Vm;
use std::env;
use std::fs;
use std::io::{self, Read, Write};
use std::process::ExitCode;

const USAGE: &str = "usage: sigmaos-bc [-l] [-q] [file ...]\n       echo 'expr' | sigmaos-bc";

fn usage() -> ! {
    eprintln!("{USAGE}");
    std::process::exit(2);
}

fn help() -> ! {
    println!("{USAGE}");
    std::process::exit(0);
}

fn main() -> ExitCode {
    let mut math_lib = false;
    let mut quiet = false;
    let mut files = Vec::new();
    for a in env::args().skip(1) {
        match a.as_str() {
            "-l" | "--mathlib" => math_lib = true,
            "-q" | "--quiet" => quiet = true,
            "-h" | "--help" => help(),
            "-v" | "--version" => {
                println!("sigmaos-bc 0.1.0");
                return ExitCode::SUCCESS;
            }
            s if s.starts_with('-') => {
                eprintln!("sigmaos-bc: unknown option {s}");
                usage();
            }
            s => files.push(s.to_string()),
        }
    }
    if !quiet {
        println!("SigmaOS bc 0.1.0 — arbitrary precision calculator");
    }
    let mut vm = Vm::new(math_lib);
    let result = if files.is_empty() {
        let mut src = String::new();
        if io::stdin().read_to_string(&mut src).is_err() {
            return ExitCode::FAILURE;
        }
        vm.run(&src)
    } else {
        let mut r = Ok(());
        for f in &files {
            match fs::read_to_string(f) {
                Ok(src) => {
                    if let Err(e) = vm.run(&src) {
                        r = Err(e);
                        break;
                    }
                }
                Err(e) => {
                    eprintln!("sigmaos-bc: {f}: {e}");
                    r = Err(sigmaos_bc::bc::BcError::Runtime("file error".into()));
                    break;
                }
            }
        }
        r
    };
    let mut out = io::stdout().lock();
    for line in &vm.out {
        let _ = write!(out, "{line}");
    }
    let _ = out.flush();
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(e) => {
            eprintln!("sigmaos-bc: {e}");
            ExitCode::FAILURE
        }
    }
}
