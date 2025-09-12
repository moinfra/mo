#!/usr/bin/env python3
"""
Automated test runner for the Mo compiler
Runs all tests and provides a comprehensive report
"""

import subprocess
import sys
import os
import time
from typing import List, Tuple, Dict

class TestRunner:
    def __init__(self):
        self.project_root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        self.test_results: Dict[str, Tuple[bool, float, str]] = {}
        
    def run_bazel_test(self, test_target: str) -> Tuple[bool, float, str]:
        """Run a single Bazel test and return (success, duration, output)"""
        print(f"Running {test_target}...", end=" ", flush=True)
        
        start_time = time.time()
        try:
            result = subprocess.run(
                ["bazel", "test", test_target, "--test_output=errors"],
                cwd=self.project_root,
                capture_output=True,
                text=True,
                timeout=300  # 5 minute timeout
            )
            duration = time.time() - start_time
            
            success = result.returncode == 0
            output = result.stdout + result.stderr
            
            if success:
                print(f"✓ ({duration:.2f}s)")
            else:
                print(f"✗ ({duration:.2f}s)")
                
            return success, duration, output
            
        except subprocess.TimeoutExpired:
            duration = time.time() - start_time
            print(f"✗ TIMEOUT ({duration:.2f}s)")
            return False, duration, "Test timed out after 5 minutes"
        except Exception as e:
            duration = time.time() - start_time
            print(f"✗ ERROR ({duration:.2f}s)")
            return False, duration, f"Failed to run test: {e}"
    
    def get_all_tests(self) -> List[str]:
        """Get list of all test targets"""
        tests = [
            # Unit tests
            "//tests:lexer_test",
            "//tests:parser_test", 
            "//tests:type_checker_test",
            "//tests:ir_test",
            "//tests:ir_builder_test",
            "//tests:ir_generator_test",
            "//tests:ir_printer_test",
            "//tests:machine_test",
            
            # Component tests
            "//tests:lra_test",
            "//tests:lsra_test",
            "//tests:target_base_test",
            "//tests:riscv_target_test",
            "//tests:machine_module_test",
            "//tests:instruction_selector_test",
            "//tests:assembly_emitter_test",
            
            # Integration tests
            "//tests:end_to_end_basic_test",
            "//tests:simple_instruction_selection_test",
            "//tests:function_lowering_test",
            "//tests:control_flow_test",
            
            # New automated testing framework tests
            "//tests:target_machine_integration_test",
            "//tests:compiler_end_to_end_test",
        ]
        return tests
    
    def run_all_tests(self) -> None:
        """Run all tests and collect results"""
        tests = self.get_all_tests()
        
        print(f"🚀 Running {len(tests)} test suites...\n")
        print("=" * 80)
        
        total_start_time = time.time()
        
        for test in tests:
            success, duration, output = self.run_bazel_test(test)
            self.test_results[test] = (success, duration, output)
        
        total_duration = time.time() - total_start_time
        
        print("\n" + "=" * 80)
        self.print_summary(total_duration)
        
        # Print failed test details
        failed_tests = [(test, result) for test, result in self.test_results.items() 
                       if not result[0]]
        
        if failed_tests:
            print(f"\n🔍 FAILURE DETAILS:")
            print("=" * 80)
            for test, (_, duration, output) in failed_tests:
                print(f"\n❌ {test} (failed in {duration:.2f}s):")
                print("-" * 60)
                # Print last 20 lines of output to avoid spam
                lines = output.split('\n')
                if len(lines) > 20:
                    print("... (output truncated)")
                    lines = lines[-20:]
                print('\n'.join(lines))
        
        # Return appropriate exit code
        if failed_tests:
            sys.exit(1)
        else:
            sys.exit(0)
    
    def print_summary(self, total_duration: float) -> None:
        """Print test summary"""
        passed = sum(1 for success, _, _ in self.test_results.values() if success)
        failed = len(self.test_results) - passed
        total_test_time = sum(duration for _, duration, _ in self.test_results.values())
        
        print(f"📊 TEST SUMMARY")
        print(f"Total test suites: {len(self.test_results)}")
        print(f"Passed: {passed} ✓")
        print(f"Failed: {failed} {'✗' if failed > 0 else ''}")
        print(f"")
        print(f"Wall time: {total_duration:.2f}s")
        print(f"Test time: {total_test_time:.2f}s")
        print(f"Success rate: {(passed/len(self.test_results)*100):.1f}%")
        
        if failed == 0:
            print(f"\n🎉 ALL TESTS PASSED! 🎉")
        else:
            print(f"\n❌ {failed} TEST SUITE(S) FAILED")
        
        # Print slowest tests
        slowest_tests = sorted(self.test_results.items(), key=lambda x: x[1][1], reverse=True)[:5]
        print(f"\n⏱️  SLOWEST TESTS:")
        for test, (success, duration, _) in slowest_tests:
            status = "✓" if success else "✗"
            print(f"  {status} {test}: {duration:.2f}s")
    
    def run_specific_categories(self, categories: List[str]) -> None:
        """Run specific test categories"""
        category_tests = {
            "unit": [
                "//tests:lexer_test",
                "//tests:parser_test", 
                "//tests:type_checker_test",
                "//tests:ir_test",
                "//tests:ir_builder_test",
                "//tests:ir_generator_test",
                "//tests:machine_test",
            ],
            "component": [
                "//tests:lra_test",
                "//tests:lsra_test",
                "//tests:target_base_test",
                "//tests:riscv_target_test",
                "//tests:instruction_selector_test",
                "//tests:assembly_emitter_test",
            ],
            "integration": [
                "//tests:end_to_end_basic_test",
                "//tests:target_machine_integration_test",
                "//tests:compiler_end_to_end_test",
            ],
            "regression": [
                "//tests:target_machine_integration_test",  # LSRA boundary condition
                "//tests:lsra_test",
            ]
        }
        
        tests_to_run = []
        for category in categories:
            if category in category_tests:
                tests_to_run.extend(category_tests[category])
            else:
                print(f"Unknown test category: {category}")
                print(f"Available categories: {', '.join(category_tests.keys())}")
                sys.exit(1)
        
        # Remove duplicates while preserving order
        tests_to_run = list(dict.fromkeys(tests_to_run))
        
        print(f"🎯 Running {len(tests_to_run)} tests in categories: {', '.join(categories)}")
        
        total_start_time = time.time()
        for test in tests_to_run:
            success, duration, output = self.run_bazel_test(test)
            self.test_results[test] = (success, duration, output)
        
        total_duration = time.time() - total_start_time
        self.print_summary(total_duration)

def main():
    runner = TestRunner()
    
    if len(sys.argv) > 1:
        # Run specific categories
        categories = sys.argv[1:]
        runner.run_specific_categories(categories)
    else:
        # Run all tests
        runner.run_all_tests()

if __name__ == "__main__":
    main()