cc_library(
    name = "machine_module",
    srcs = ["machine_module.cc"],
    hdrs = ["machine_module.h"],
    deps = [
        "//src:ir",
        "//src:machine",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "instruction_selector",
    srcs = ["instruction_selector.cc"],
    hdrs = ["instruction_selector.h"],
    deps = [
        "//src:ir",
        "//src:machine",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "assembly_emitter",
    srcs = ["assembly_emitter.cc"],
    hdrs = ["assembly_emitter.h"],
    deps = [
        "//src:machine",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "type_lowering",
    srcs = ["type_lowering.cc"],
    hdrs = ["type_lowering.h"],
    deps = [
        "//src:ir",
        "//src:machine",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "frame_lowering",
    srcs = ["frame_lowering.cc"],
    hdrs = ["frame_lowering.h"],
    deps = [
        "//src:ir",
        "//src:machine",
        "//src/reg_alloc:lsra",
        "//src/targets:riscv_target",
    ],
    visibility = ["//visibility:public"],
)

cc_library(
    name = "calling_convention",
    srcs = ["calling_convention.cc"],
    hdrs = ["calling_convention.h"],
    deps = [
        "//src:machine",
        "//src:ir",
        "//src/targets:arm64_target",
        "//src/targets:riscv_target",
    ],
    visibility = ["//visibility:public"],
)