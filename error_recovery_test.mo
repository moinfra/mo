fn main() -> int {
    let undefined_var = unknown_symbol;  // Should trigger ErrorType 
    let valid_var = 42;
    let invalid_addr = &(valid_var + 1);  // Should trigger ErrorType for address-of rvalue
    let invalid_deref = *valid_var;       // Should trigger ErrorType for deref of non-pointer
    return valid_var;  // Should still work
}