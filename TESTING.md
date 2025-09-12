# Mo Compiler - Automated Testing Framework

This document describes the comprehensive automated testing framework for the Mo compiler.

## Overview

The testing framework provides comprehensive coverage of the Mo compiler pipeline:

- **Unit Tests**: Individual components (lexer, parser, type checker, IR generation)
- **Component Tests**: Backend components (register allocation, instruction selection, assembly emission)  
- **Integration Tests**: Target machine architecture, end-to-end compilation
- **Regression Tests**: Specific bug fixes (LSRA boundary conditions, target decoupling)

## Quick Start

### Run All Tests
```bash
# Run complete test suite
./scripts/run_all_tests.py

# Run specific test categories
./scripts/run_all_tests.py integration
./scripts/run_all_tests.py unit component
```

### Run Individual Tests
```bash
# Run specific test
bazel test //tests:target_machine_integration_test

# Run with verbose output
bazel test //tests:compiler_end_to_end_test --test_output=all
```

## Test Categories

### Unit Tests
- `lexer_test`: Tokenization and lexical analysis
- `parser_test`: AST generation and syntax validation
- `type_checker_test`: Type system validation
- `ir_test`: IR representation correctness
- `ir_builder_test`: IR construction utilities
- `ir_generator_test`: AST-to-IR translation
- `machine_test`: Machine representation

### Component Tests
- `lsra_test`: Linear scan register allocation
- `instruction_selector_test`: Instruction selection
- `assembly_emitter_test`: Assembly code generation
- `riscv_target_test`: RISC-V specific components

### Integration Tests
- `target_machine_integration_test`: **NEW** - Tests TargetMachine architecture
  - Verifies both RISC-V and ARM64 targets work through unified interface
  - Tests LSRA boundary condition regression (Commit 3.1 fix)
  - Validates register allocation improvements (Commit 3.2 decoupling)

- `compiler_end_to_end_test`: **NEW** - Full compiler pipeline tests
  - Compiles actual Mo source code to assembly
  - Tests both RISC-V and ARM64 targets
  - Validates complete toolchain integration
  - Includes error handling and edge case testing

- `end_to_end_basic_test`: Basic IR-to-assembly tests

### Regression Tests
Tests for specific bug fixes:
- **LSRA Boundary Condition Fix** (Commit 3.1): Prevents infinite loops in register allocation
- **Target Decoupling** (Commit 3.2): Ensures register allocator works with different targets
- **TargetMachine Architecture** (Commit 3.3): Validates unified target interface

## New Testing Infrastructure (Commit 3.4)

### Target Machine Integration Testing
The `target_machine_integration_test` validates:
- ✅ TargetMachine factory pattern works correctly
- ✅ Both RISC-V and ARM64 targets produce valid assembly
- ✅ Register allocation works across different targets  
- ✅ LSRA boundary condition regression is fixed
- ✅ Complex functions with high register pressure

### Full Compiler Pipeline Testing  
The `compiler_end_to_end_test` validates:
- ✅ Mo source → Parse → TypeCheck → IR → Machine → Assembly
- ✅ Error handling at each stage
- ✅ Cross-target compilation (RISC-V + ARM64)
- ✅ Register allocation stress testing
- ✅ Multiple function compilation

### Automated Test Runner
The `scripts/run_all_tests.py` provides:
- ✅ Comprehensive test execution
- ✅ Detailed success/failure reporting
- ✅ Performance timing and bottleneck identification
- ✅ Category-based test selection
- ✅ Failure detail reporting with truncated output

## Test Examples

### Running New Integration Tests
```bash
# Test TargetMachine architecture with both targets
bazel test //tests:target_machine_integration_test --test_output=all

# Test full Mo compilation pipeline
bazel test //tests:compiler_end_to_end_test --test_output=all
```

### Running Regression Tests
```bash
# Test LSRA fixes and target decoupling
./scripts/run_all_tests.py regression
```

### Running by Category
```bash
# Run all integration tests
./scripts/run_all_tests.py integration

# Run unit tests only  
./scripts/run_all_tests.py unit

# Run multiple categories
./scripts/run_all_tests.py unit component integration
```

## Test Output

### Success Example
```
🚀 Running 18 test suites...
===============================================================================
Running //tests:target_machine_integration_test... ✓ (2.34s)
Running //tests:compiler_end_to_end_test... ✓ (3.21s)
...
===============================================================================
📊 TEST SUMMARY
Total test suites: 18
Passed: 18 ✓
Failed: 0 
Wall time: 45.67s
Test time: 67.89s
Success rate: 100.0%

🎉 ALL TESTS PASSED! 🎉
```

### Failure Example  
```
Running //tests:compiler_end_to_end_test... ✗ (1.23s)
===============================================================================
📊 TEST SUMMARY  
Total test suites: 18
Passed: 17 ✓
Failed: 1 ✗
Success rate: 94.4%

❌ 1 TEST SUITE(S) FAILED

🔍 FAILURE DETAILS:
===============================================================================
❌ //tests:compiler_end_to_end_test (failed in 1.23s):
------------------------------------------------------------
FAILED: ARM64 compilation failed for SimpleFunction: LSRA failed: ...
```

## Continuous Integration

The testing framework is designed for CI/CD integration:

```bash
# In CI pipeline
./scripts/run_all_tests.py
if [ $? -eq 0 ]; then
    echo "All tests passed - deployment ready"
else  
    echo "Tests failed - blocking deployment"
    exit 1
fi
```

## Coverage

The automated testing framework provides comprehensive coverage:

- **Frontend**: Lexing, parsing, type checking (existing tests)
- **IR Generation**: AST-to-IR translation (existing tests) 
- **Backend**: Instruction selection, register allocation, assembly emission (existing + new)
- **Cross-Target**: RISC-V and ARM64 support (new)
- **Integration**: Full compilation pipeline (new)
- **Regression**: Specific bug fixes (new)

## Performance

Test execution is optimized for developer productivity:
- Parallel test execution where possible
- Timeout protection (5min per test)
- Performance timing and bottleneck identification
- Truncated failure output to avoid spam
- Category-based test selection for targeted testing

This framework ensures the Mo compiler remains reliable and correct as it continues to evolve.