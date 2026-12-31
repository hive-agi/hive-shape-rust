use rustmod::{describe, Memory};

fn main() {
    let mut m = Memory::new();
    m.save("greeting".to_string(), describe().to_string());
    println!("{:?}", m.get("greeting"));
}
