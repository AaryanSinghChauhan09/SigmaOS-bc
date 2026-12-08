use sigmaos_bc::bc::Vm;

fn run(src: &str) -> String {
    run_l(src, false)
}
fn run_l(src: &str, math: bool) -> String {
    let mut vm = Vm::new(math);
    vm.run(src).unwrap();
    vm.out.concat()
}

#[test]
fn arith_and_scale() {
    assert_eq!(run("2+3*4\n"), "14\n");
    assert_eq!(run("10/3\n"), "3\n");
    assert_eq!(run("scale=4;10/3\n"), "3.3333\n");
    assert_eq!(run("scale=2;10%3\n"), ".01\n");
    assert_eq!(run("-2^2\n"), "4\n");
    assert_eq!(run("2^-3\nscale=5;2^-3\n"), "0\n.12500\n");
}

#[test]
fn assign_no_echo() {
    assert_eq!(run("x=5\n"), "");
    assert_eq!(run("x=5;x*2\nx+=3;x\n"), "10\n8\n");
    assert_eq!(run("a[1]=7\na[1]\n"), "7\n");
}

#[test]
fn control_flow() {
    assert_eq!(run("for(i=0;i<3;i++) i\n"), "0\n1\n2\n");
    assert_eq!(run("i=0;while(i<3){i;i++}\n"), "0\n0\n1\n1\n2\n2\n");
    assert_eq!(run("if(0)1 else 2\n"), "2\n");
    assert_eq!(run("for(j=0;j<9;j++){if(j==3)break;j}\n"), "0\n1\n2\n");
}

#[test]
fn functions() {
    assert_eq!(run("define f(x){ return x*2 }\nf(21)\n"), "42\n");
    assert_eq!(
        run("define g(x){ auto t; t=x+1; return t }\ng(10)\n"),
        "11\n"
    );
    assert_eq!(
        run("define fact(n){ if(n<=1) return 1; return n*fact(n-1) }\nfact(10)\n"),
        "3628800\n"
    );
}

#[test]
fn strings_and_print() {
    assert_eq!(run("\"hi\"\n"), "hi");
    assert_eq!(run("print \"a\",\"b\",\"\\n\"\n1+1\n"), "ab\n2\n");
    assert_eq!(run("print \"x\", 5, \"\\n\"\n"), "x5\n");
}

#[test]
fn radix() {
    assert_eq!(run("obase=16;255\n"), "FF\n");
    assert_eq!(run("obase=16;255.5\n"), "FF.8\n");
    assert_eq!(run("ibase=16;FF\n"), "255\n");
    assert_eq!(run("ibase=2;19\n"), "3\n");
    assert_eq!(run("obase=2;scale=4;.5\n"), ".1000\n");
    assert_eq!(run("obase=22;1000\n"), " 02 01 10\n");
}

#[test]
fn builtins() {
    assert_eq!(run("length(123.4500)\nscale(123.4500)\n"), "7\n4\n");
    assert_eq!(run("length(0.001)\nlength(-42.5)\n"), "3\n3\n");
    assert_eq!(run("scale=4;sqrt(2)\n"), "1.4142\n");
}

#[test]
fn runtime_errors_continue() {
    let mut vm = Vm::new(false);
    // 1/0 reports to stderr and continues; parse errors abort
    vm.run("1/0\n5\n").unwrap();
    assert_eq!(vm.out.concat(), "5\n");
}

#[test]
fn math_lib() {
    assert_eq!(
        run_l("scale=20;e(1);l(10);s(1);c(1);a(1)\n", true),
        "2.71828182845904523536\n2.30258509299404568401\n.84147098480789650665\n.54030230586813971740\n.78539816339744830961\n"
    );
}

#[test]
fn dc_stack() {
    use sigmaos_bc::dc::Dc;
    let mut d = Dc::new();
    d.exec("5 3 -p 2 4 *p 10 3 %p 2 v p\n").unwrap();
    assert_eq!(d.out, "2\n8\n1\n1\n");
    d.exec("9 k 10 3 /p\n").unwrap();
    assert!(d.out.contains("3.333333333"));
}
