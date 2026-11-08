use std::env::args;
use std::fs::File;
use std::io::Read;

mod builtin;
mod decoder;
mod runtime;
mod value;

fn print_usage() {
    println!("Usage: minir <file.mbc>");
}

fn main() -> std::io::Result<()> {
    if args().count() != 2 {
        print_usage();
        return Ok(());
    }

    let filename = args().nth(1).unwrap();
    let mut file = File::open(&filename)?;
    let mut buffer = Vec::new();
    file.read_to_end(&mut buffer)?;

    let program = decoder::decode(&buffer);
    runtime::run(program);

    Ok(())
}
