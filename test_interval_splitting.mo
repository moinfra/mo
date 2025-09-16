fn test_interval_splitting() -> int {
    // Long-lived but infrequently used variable A
    let long_lived_var = 100;
    
    // Many short variables to create register pressure
    let v1 = 1;
    let v2 = 2; 
    let v3 = 3;
    let v4 = 4;
    let v5 = 5;
    let v6 = 6;
    let v7 = 7;
    let v8 = 8;
    let v9 = 9;
    let v10 = 10;
    let v11 = 11;
    let v12 = 12;
    let v13 = 13;
    let v14 = 14;
    let v15 = 15;
    
    // Intensive computation with short-lived variables (high register pressure)
    let intensive_result = v1 + v2 + v3 + v4 + v5 + v6 + v7 + v8;
    let more_intensive = v9 + v10 + v11 + v12 + v13 + v14 + v15;
    let temp_sum = intensive_result + more_intensive;
    
    // Now use the long_lived_var again - this creates the scenario where
    // the long interval conflicts with short, high-usage intervals
    let final_result = long_lived_var + temp_sum;
    
    return final_result;
}