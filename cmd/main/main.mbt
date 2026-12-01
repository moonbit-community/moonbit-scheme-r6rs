///|
let help_message : String =
  #|R6RS Scheme interpreter (MoonBit)
  #|
  #|Usage:
  #|  scheme-r6rs [OPTIONS] [FILE]
  #|
  #|Options:
  #|  -e, --eval EXPR     Evaluate EXPR and print result
  #|  -                  Read program from stdin
  #|  -h, --help          Show this help
  #|  --version           Print version
  #|
  #|Notes:
  #|  - If FILE is omitted, stdin is used.
  #|

///|
const VERSION : String = "0.1.0"

///|
struct Options {
  mut eval : String?
  mut path : String?
  mut show_help : Bool
  mut show_version : Bool
}

///|
async fn print_usage() -> Unit {
  @stdio.stdout.text.write(help_message)
}

///|
async fn print_version() -> Unit {
  @stdio.stdout.text.write("scheme-r6rs \{VERSION}\n")
}

///|
async fn read_program_source(path : String?) -> String {
  match path {
    None | Some("-") => @stdio.stdin.text.read_all()
    Some(p) => @fs.read_text(p)
  }
}

///|
async fn eval_and_print(src : String) -> Unit {
  try @scheme_r6rs.eval_program(src) catch {
    err => {
      @stdio.stderr.text.write("error: \{err}\n")
      exit(1)
    }
  } noraise {
    value =>
      @stdio.stdout.text..write(@scheme_r6rs.value_to_string(value)).write("\n")
  }
}

///|
async fn main {
  let options : Options = {
    eval: None,
    path: None,
    show_help: false,
    show_version: false,
  }

  for args = @env.args()[1:] {
    match args {
      [] => break
      ["-h" | "--help", ..] => {
        options.show_help = true
        break
      }
      ["--version", ..] => {
        options.show_version = true
        break
      }
      ["-e" | "--eval" as opt, .. rest] => {
        guard rest is [expr, .. rest] else {
          @stdio.stderr.text.write("error: expected EXPR after \{opt}\n")
          print_usage()
          exit(2)
        }
        options.eval = Some(expr)
        continue rest
      }
      ["-", .. rest] => {
        options.path = Some("-")
        continue rest
      }
      [arg, ..] if arg.has_prefix("-") => {
        @stdio.stderr.text.write("error: unknown option `\{arg}`\n")
        print_usage()
        exit(2)
      }
      [path, .. rest] => {
        options.path = Some(path)
        continue rest
      }
    }
  }

  if options.show_help {
    print_usage()
    return
  }
  if options.show_version {
    print_version()
    return
  }

  match options.eval {
    Some(src) => eval_and_print(src)
    None => {
      let src = read_program_source(options.path)
      eval_and_print(src)
    }
  }
}

///|
#cfg(target="native")
extern "C" fn exit(code : Int32) = "exit"
