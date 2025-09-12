struct Point {
    x: int,
    y: int
}

struct Complex {
    name: string,
    value: int,
    point: Point
}

fn test_struct() -> int {
    let p = Point { x: 10, y: 20 };
    let c = Complex { 
        name: "test", 
        value: 42,
        point: Point { x: 1, y: 2 }
    };
    return c.value;
}

fn main() -> int {
    return test_struct();
}