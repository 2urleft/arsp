mod ast;
mod check;
mod emit;
mod lower;
mod reader;
mod sexp;

use std::path::{Path, PathBuf};
use std::process::Command;

const SAMPLE: &str = r#"
(fn fib ((n : u32)) : u64
  (match n
    (0 0)
    (1 1)
    (_ (+ (fib (- n 1)) (fib (- n 2))))))

; main's return value becomes the exit code; (print x) shows a value
(fn main () : i32
  (do
    (print (fib 10))
    0))
"#;

fn report(errors: &[String]) -> ! {
    for e in errors {
        eprintln!("error: {e}");
    }
    let s = if errors.len() == 1 { "" } else { "s" };
    eprintln!("\n{} error{s}", errors.len());
    std::process::exit(1);
}

/// Try a few common C compilers; return the name of the one that worked.
fn compile_c(c_path: &Path, exe_path: &Path) -> Result<String, String> {
    let candidates: [(&str, &[&str]); 4] = [("zig", &["cc"]), ("clang", &[]), ("gcc", &[]), ("cc", &[])];
    for (prog, pre) in candidates {
        let result = Command::new(prog)
            .args(pre)
            .arg("-O2")
            .arg(c_path)
            .arg("-o")
            .arg(exe_path)
            .output();
        match result {
            Err(_) => continue, // not installed, try the next one
            Ok(out) if out.status.success() => return Ok(pre.iter().fold(prog.to_string(), |a, p| format!("{a} {p}"))),
            Ok(out) => return Err(format!("{prog} could not compile the C file:\n{}", String::from_utf8_lossy(&out.stderr))),
        }
    }
    Err("no C compiler found (looked for zig, clang, gcc, cc)".to_string())
}

fn main() {
    // `cargo run -- file.arsp` compiles a file; with no argument it compiles SAMPLE
    let (src, path) = match std::env::args().nth(1) {
        Some(path) => {
            let src = std::fs::read_to_string(&path).unwrap_or_else(|e| {
                eprintln!("can't read {path}: {e}");
                std::process::exit(1);
            });
            (src, PathBuf::from(path))
        }
        None => (SAMPLE.to_string(), PathBuf::from("sample.arsp")),
    };

    // 1. read: a missing bracket makes the rest of the file meaningless,
    //    so this stage can only report one error
    let forms = reader::parse(&src).unwrap_or_else(|e| report(&[e]));

    // 2. lower: reports the first mistake in each function
    let mut program = lower::lower_program(&forms).unwrap_or_else(|errs| {
        eprintln!("(fix these first; type checking starts once every function is well-formed)\n");
        report(&errs)
    });

    // 3. type check: reports every mistake it can find
    if let Err(errs) = check::check_program(&mut program) {
        report(&errs);
    }

    // 4. generate C
    let c_src = emit::emit_program(&program).unwrap_or_else(|e| report(&[e]));
    let c_path = path.with_extension("c");
    std::fs::write(&c_path, c_src).unwrap_or_else(|e| {
        eprintln!("can't write {}: {e}", c_path.display());
        std::process::exit(1);
    });
    println!("wrote {}", c_path.display());

    // 5. compile the C to an executable
    let exe_path = path.with_extension(if cfg!(windows) { "exe" } else { "" });
    match compile_c(&c_path, &exe_path) {
        Ok(compiler) => {
            println!("compiled with {compiler}: {}", exe_path.display());
            println!("(print x) shows a value; main's return value becomes the exit code");
            if cfg!(windows) {
                println!("run it, then look at the exit code with:  echo $LASTEXITCODE   (PowerShell)");
            } else {
                println!("run it, then look at the exit code with:  echo $?");
            }
        }
        Err(e) => {
            eprintln!("{e}");
            eprintln!("the C file is still there; compile it yourself, for example:  zig cc -O2 {} -o {}", c_path.display(), exe_path.display());
            std::process::exit(1);
        }
    }
}