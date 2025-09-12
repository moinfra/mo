fn test_if_else(x: int) -> int {
    if x > 0 {
        return x + 1;
    } else {
        return x - 1;
    }
}

fn test_nested_loop(n: int) -> int {
    let result = 0;
    let i = 0;
    
    while i < n {
        let j = 0;
        while j < i {
            result = result + 1;
            j = j + 1;
        }
        i = i + 1;
    }
    
    return result;
}