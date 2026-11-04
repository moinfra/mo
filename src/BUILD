cc_library(
    name = "utils",
    srcs = ["mo_debug.cc"],
    hdrs = ["mo_debug.h"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "lexer",
    srcs = ["lexer.cc"],
    hdrs = ["lexer.h"],
    deps = [":utils",
        # "@icu//:icuuc", # unicode identifier support
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "parser",
    srcs = ["parser.cc", "ast.cc", "ast_type.cc"],
    hdrs = ["parser.h", "ast.h", "ast_type.h"],
    deps = [":lexer"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "diagnostics",
    hdrs = ["diagnostics.h"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "type_checker",
    srcs = ["type_checker.cc", "ast.cc", "ast_type.cc", "ast_scope.cc"],
    hdrs = ["type_checker.h", "ast.h", "ast_type.h", "ast_scope.h"],
    deps = [":lexer", ":diagnostics"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ast_printer_yaml",
    srcs = ["ast_printer_yaml.cc"],
    hdrs = ["ast_printer_yaml.h"],
    deps = [":parser"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ast_printer",
    srcs = ["ast_printer.cc"],
    hdrs = ["ast_printer.h"],
    deps = [":parser"],
    visibility = ["//visibility:public"],
)

cc_binary(
    name = "print_ast",
    srcs = ["ast_printer_bin.cc"],
    deps = [":ast_printer_yaml"],
)

cc_binary(
    name = "mo_compiler",
    srcs = ["mo_compiler.cc"],
    deps = [
        ":parser",
        ":type_checker", 
        ":diagnostics",
        ":ir_generator",
        ":ir_printer",
        ":machine",
        ":target_machine_registry",
        ":constant_folding",
        ":pass_framework",
        ":analysis_framework",
        ":dominator_tree_analysis",
        ":dominance_frontier_analysis",
        ":constant_folding_pass",
        ":mem2reg_pass",
        "//src/reg_alloc:lsra",
        "//src/codegen:frame_lowering",
    ],
)

cc_library(
    name = "ir",
    srcs = ["ir.cc"],
    hdrs = ["ir.h"],
    deps = [":utils"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ir_builder",
    srcs = ["ir_builder.cc"],
    hdrs = ["ir_builder.h"],
    deps = [":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "type_descriptor",
    hdrs = ["type_descriptor.h"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ast_type_descriptor_factory", 
    srcs = ["ast_type_descriptor_factory.cc"],
    hdrs = ["ast_type_descriptor_factory.h"],
    deps = [":type_descriptor", ":parser", ":utils"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ir_generator",
    srcs = ["ir_generator.cc", "ir_scope.cc"],
    hdrs = ["ir_generator.h", "ir_scope.h"],
    deps = [":parser", ":ir_builder", ":type_descriptor", ":ast_type_descriptor_factory"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "ir_printer",
    # srcs = ["ir_printer.cc"],
    hdrs = ["ir_printer.h"],
    deps = [":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "machine_frame",
    srcs = ["machine_frame.cc"],
    hdrs = ["machine_frame.h"],
    deps = [":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "machine",
    srcs = ["machine.cc", "lra.cc", "reg_alloc.cc"],
    hdrs = ["machine.h", "lra.h", "reg_alloc.h"],
    deps = [":utils", ":ir", ":machine_frame"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "analysis_framework",
    hdrs = ["analysis/analysis.h"],
    deps = [":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "pass_framework",
    srcs = ["pass.cc"],
    hdrs = ["pass.h"],
    deps = [":analysis_framework", ":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "dominator_tree",
    srcs = ["analysis/dominator_tree.cc"],
    hdrs = ["analysis/dominator_tree.h"],
    deps = [":ir", ":utils"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "dominator_tree_analysis",
    srcs = ["analysis/dominator_tree_analysis.cc"],
    hdrs = ["analysis/dominator_tree_analysis.h"],
    deps = [":analysis_framework", ":dominator_tree", ":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "dominance_frontier",
    srcs = ["analysis/dominance_frontier.cc"],
    hdrs = ["analysis/dominance_frontier.h"],
    deps = [":ir", ":utils", ":dominator_tree"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "dominance_frontier_analysis",
    srcs = ["analysis/dominance_frontier_analysis.cc"],
    hdrs = ["analysis/dominance_frontier_analysis.h"],
    deps = [":analysis_framework", ":dominator_tree_analysis", ":dominance_frontier", ":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "mem2reg",
    srcs = ["analysis/mem2reg.cc"],
    hdrs = ["analysis/mem2reg.h"],
    deps = [":ir", ":ir_builder", ":utils", ":dominator_tree", ":dominance_frontier"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "constant_folding",
    srcs = ["analysis/constant_folding.cc"],
    hdrs = ["analysis/constant_folding.h"],
    deps = [":ir", ":ir_builder", ":utils", ":lexer"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "mem2reg_pass",
    srcs = ["analysis/mem2reg_pass.cc"],
    hdrs = ["analysis/mem2reg_pass.h"],
    deps = [":pass_framework", ":mem2reg", ":ir"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "constant_folding_pass",
    srcs = ["analysis/constant_folding_pass.cc"],
    hdrs = ["analysis/constant_folding_pass.h"],
    deps = [":pass_framework", ":constant_folding", ":ir"],
    visibility = ["//visibility:public"],
)

cc_binary(
    name = "test_dominator_tree",
    srcs = ["test_dominator_tree.cc"],
    deps = [":dominator_tree"],
)

cc_binary(
    name = "test_dominance_frontier",
    srcs = ["test_dominance_frontier.cc"],
    deps = [":dominance_frontier"],
)

cc_binary(
    name = "test_mem2reg",
    srcs = ["test_mem2reg.cc"],
    deps = [":mem2reg", ":ir_printer"],
)

cc_binary(
    name = "test_mem2reg_simple",
    srcs = ["test_mem2reg_simple.cc"],
    deps = [":mem2reg"],
)

cc_binary(
    name = "test_lsra_simple",
    srcs = ["test_lsra_simple.cc"],
)

cc_binary(
    name = "test_lsra_decoupled",
    srcs = ["test_lsra_decoupled.cc"],
)

cc_binary(
    name = "test_new_pass_system",
    srcs = ["test_new_pass_system.cc"],
    deps = [
        ":ir",
        ":ir_builder",
        ":analysis_framework",
        ":dominator_tree_analysis",
        ":dominance_frontier_analysis",
    ],
)

cc_binary(
    name = "test_transformation_passes",
    srcs = ["test_transformation_passes.cc"],
    deps = [
        ":ir",
        ":ir_builder",
        ":pass_framework",
        ":analysis_framework",
        ":dominator_tree_analysis",
        ":dominance_frontier_analysis",
        ":mem2reg_pass",
        ":constant_folding_pass",
    ],
)

cc_binary(
    name = "test_instruction_deletion",
    srcs = ["test_instruction_deletion.cc"],
    deps = [
        ":ir",
        ":ir_builder",
        ":mem2reg",
    ],
)

cc_binary(
    name = "test_undef_values",
    srcs = ["test_undef_values.cc"],
    deps = [
        ":ir",
        ":ir_builder",
        ":mem2reg",
    ],
)

cc_library(
    name = "target_machine",
    hdrs = ["target_machine.h"],
    deps = [":machine"],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "target_machine_registry",
    srcs = ["target_machine_registry.cc"],
    hdrs = ["target_machine.h"],
    deps = [
        ":target_machine",
        ":riscv_target_machine",
        ":arm64_target_machine",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "riscv_target_machine",
    srcs = ["riscv_target_machine.cc"],
    hdrs = ["riscv_target_machine.h"],
    deps = [
        ":target_machine",
        "//src/targets:riscv_target",
        "//src/targets:riscv_instruction_selector",
        "//src/targets:riscv_assembly_emitter",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "arm64_target_machine",
    srcs = ["arm64_target_machine.cc"],
    hdrs = ["arm64_target_machine.h"],
    deps = [
        ":target_machine",
        "//src/targets:arm64_target",
        "//src/targets:arm64_instruction_selector",
        "//src/targets:arm64_assembly_emitter",
    ],
    visibility = ["//visibility:public"],
)
