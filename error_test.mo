struct Point {
    x: int,
    y: undefined_type  // This should cause an error
}

fn main() -> int {
    let p = Point { x: 10, z: 20 };  // 'z' doesn't exist in Point
    let invalid = p.x + "string";   // Type mismatch
    return invalid;
}