#include "gtest/gtest.h"
#include "src/ir.h"
#define NOP(x) ((void)(x))

TEST(TruncateValueTest, UnsignedTruncation)
{
    // Test unsigned truncation
    ASSERT_EQ(truncate_value(0xFFFFFFFFFFFFFFFF, 8, true), 0xFF);
    ASSERT_EQ(truncate_value(0x123456789ABCDEF0, 16, true), 0xDEF0);
    ASSERT_EQ(truncate_value(0x123456789ABCDEF0, 32, true), 0x9ABCDEF0);
    ASSERT_EQ(truncate_value(0x123456789ABCDEF0, 64, true), 0x123456789ABCDEF0);
    ASSERT_EQ(truncate_value(0x123, 0, true), 0x123); // Case where bit_width = 0
}

TEST(TruncateValueTest, SignedTruncationPositive)
{
    // Test signed truncation, positive numbers
    ASSERT_EQ(truncate_value(0x7F, 8, false), 0x7F);
    ASSERT_EQ(truncate_value(0x7FFF, 16, false), 0x7FFF);
    ASSERT_EQ(truncate_value(0x7FFFFFFF, 32, false), 0x7FFFFFFF);
}

TEST(TruncateValueTest, SignedTruncationNegative)
{
    // Test signed truncation, negative numbers
    ASSERT_EQ(truncate_value(0x80, 8, false), static_cast<uint64_t>(0xFFFFFFFFFFFFFF80));
    ASSERT_EQ(truncate_value(0x8000, 16, false), static_cast<uint64_t>(0xFFFFFFFFFFFF8000));
    ASSERT_EQ(truncate_value(0x80000000, 32, false), static_cast<uint64_t>(0xFFFFFFFF80000000));
}

TEST(TruncateValueTest, SignedTruncationEdgeCases)
{
    // Test signed truncation, edge cases
    ASSERT_EQ(truncate_value(0x00, 8, false), 0x00);                                      // Minimum value
    ASSERT_EQ(truncate_value(0xFF, 8, false), static_cast<uint64_t>(0xFFFFFFFFFFFFFFFF)); // Maximum value
    ASSERT_EQ(truncate_value(0x8000000000000000, 64, false), 0x8000000000000000);         // 64-bit negative minimum
    ASSERT_EQ(truncate_value(0x7FFFFFFFFFFFFFFF, 64, false), 0x7FFFFFFFFFFFFFFF);         // 64-bit positive maximum
}

TEST(TruncateValueTest, ZeroBits)
{
    // Test the case where bit_width is 0
    ASSERT_EQ(truncate_value(0x12345678, 0, true), 0x12345678);
    ASSERT_EQ(truncate_value(0x12345678, 0, false), 0x12345678);
}

TEST(TruncateValueTest, VariousInputs)
{
    // Test with more various input values
    ASSERT_EQ(truncate_value(0xABCDEF1234567890, 4, true), 0x0);
    ASSERT_EQ(truncate_value(0xABCDEF1234567890, 4, false), 0x0);
    ASSERT_EQ(truncate_value(0x10, 5, true), 0x10);
    ASSERT_EQ(truncate_value(0x10, 5, false), static_cast<uint64_t>(0xFFFFFFFFFFFFFFF0));
    ASSERT_EQ(truncate_value(0x1F, 5, false), static_cast<uint64_t>(0xFFFFFFFFFFFFFFFF));
}

TEST(TruncateValueTest, BitsEqualTo64)
{
    // Test the case where bit_width is equal to 64
    ASSERT_EQ(truncate_value(0xFFFFFFFFFFFFFFFF, 64, true), 0xFFFFFFFFFFFFFFFF);
    ASSERT_EQ(truncate_value(0x8000000000000000, 64, false), 0x8000000000000000);
    ASSERT_EQ(truncate_value(0x7FFFFFFFFFFFFFFF, 64, false), 0x7FFFFFFFFFFFFFFF);
    ASSERT_EQ(truncate_value(0x123456789ABCDEF0, 64, true), 0x123456789ABCDEF0);
}

TEST(TypeSystem, VoidType)
{
    Module m;
    auto *voidType = m.get_void_type();
    EXPECT_EQ(voidType->size(), 0);
    EXPECT_EQ(voidType, m.get_void_type());
}

TEST(TypeSystem, IntegerType)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    EXPECT_EQ(i32->bit_width(), 32);
    EXPECT_EQ(i32->size(), 4); // 32 bit_width = 4 bytes

    IntegerType *i8 = m.get_integer_type(8);
    EXPECT_EQ(i8->bit_width(), 8);
    EXPECT_EQ(i8->size(), 1); // 8 bit_width = 1 byte
}

TEST(TypeSystem, PointerType)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    PointerType *ptrType = m.get_pointer_type(i32);
    EXPECT_EQ(ptrType->element_type(), i32);
}

TEST(TypeSystem, ArrayType)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    ArrayType *arrayType = m.get_array_type(i32, 10);
    EXPECT_EQ(arrayType->num_elements(), 10);
    EXPECT_EQ(arrayType->element_type(), i32);
    EXPECT_EQ(arrayType->size(), 40); // 10 * 4 bytes
}

TEST(TypeSystem, StructType)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    std::vector<MemberInfo> member_infos = {{"a", i32}, {"b", i32}};
    StructType *structType = m.get_struct_type("MyStruct", member_infos);
    EXPECT_EQ(structType->get_member_type(0), i32);
    EXPECT_EQ(structType->get_member_offset(0), 0);
    EXPECT_EQ(structType->get_member_offset(1), 4);
    EXPECT_EQ(structType->size(), 8);
}

TEST(TypeSystem, VectorType)
{
    Module m;
    Type *i32 = m.get_integer_type(32);
    VectorType *vec4xi32 = m.get_vector_type(i32, 4);

    std::cout << "Vector type: " << vec4xi32->name() << std::endl;
    std::cout << "Size: " << vec4xi32->size() << " bytes" << std::endl;
    std::cout << "Bits: " << vec4xi32->bit_width() << " bit_width" << std::endl;

    EXPECT_EQ(vec4xi32->num_elements(), 4);
    EXPECT_EQ(vec4xi32->element_type(), i32);
    EXPECT_EQ(vec4xi32->name(), "<4 x i32>");
    EXPECT_EQ(vec4xi32->size(), 16);  // 4 * 4 bytes
    EXPECT_EQ(vec4xi32->bit_width(), 128); // 4 * 32 bit_width
}

TEST(TypeSystem, FunctionType)
{
    Module m;
    Type *i32 = m.get_integer_type(32);
    Type *f32 = m.get_float_type(32);

    std::vector<Type *> param_types = {i32, f32};
    FunctionType *func_type = m.get_function_type(i32, param_types);

    std::cout << "Function type: " << func_type->name() << std::endl;

    EXPECT_EQ(func_type->return_type(), i32);
    EXPECT_EQ(func_type->param_types().size(), 2);
    EXPECT_EQ(func_type->param_types()[0], i32);
    EXPECT_EQ(func_type->param_types()[1], f32);
    EXPECT_EQ(func_type->name(), "i32 (i32, f32)");
}

// TEST(ValueUser, ValueLifecycle) {
//     Module m;
//     IntegerType *i32 = m.get_integer_type( 32);
//     Value *v1 = new Value(i32, "v1");
//     Value *v2 = new Value(i32, "v2");

//     v1->add_user(reinterpret_cast<User *>(v2));
//     EXPECT_EQ(v1->users().size(), 1);

//     delete v2;
//     EXPECT_EQ(v1->users().size(), 0); // 验证 User 被销毁时自动更新
// }

// TEST(ValueUser, UserOperandManagement) {
//     Module m;
//     IntegerType *i32 = m.get_integer_type( 32);
//     User *u = new User(i32, "u");
//     Value *v = new Value(i32, "v");

//     u->set_operand(0, v);
//     EXPECT_EQ(u->operand(0), v);
//     EXPECT_EQ(v->users().size(), 1);

//     u->remove_use_of(v);
//     EXPECT_EQ(v->users().size(), 0);
// }

TEST(BasicBlockInstruction, InstructionList)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb = f->create_basic_block("bb");

    Instruction *inst1 = Instruction::create(Opcode::Add, i32, {}, bb);
    Instruction *inst2 = Instruction::create(Opcode::Sub, i32, {}, bb);

    EXPECT_EQ(bb->first_instruction(), inst1);
    EXPECT_EQ(bb->last_instruction(), inst2);
    EXPECT_EQ(inst1->next(), inst2);
    EXPECT_EQ(inst2->prev(), inst1);
}

TEST(BasicBlockInstruction, ControlFlow)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb1 = f->create_basic_block("bb1");
    BasicBlock *bb2 = f->create_basic_block("bb2");

    BranchInst *br = BranchInst::create(bb2, bb1);
    EXPECT_EQ(bb1->successors().size(), 1);
    EXPECT_EQ(bb1->successors()[0], bb2);
    EXPECT_EQ(bb2->predecessors().size(), 1);
    EXPECT_EQ(bb2->predecessors()[0], bb1);
    NOP(br);
}

TEST(Function, FunctionParameters)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    PointerType *ptrType = m.get_pointer_type(i32);
    Function *f = m.create_function("func", i32, {{"a", i32}, {"b", ptrType}});

    EXPECT_EQ(f->param_types().size(), 2);
    EXPECT_EQ(f->param_types()[0], i32);
    EXPECT_EQ(f->param_types()[1], ptrType);
}

TEST(Module, TypeUniqueness)
{
    Module m;
    IntegerType *i32_1 = m.get_integer_type(32);
    IntegerType *i32_2 = m.get_integer_type(32);
    EXPECT_EQ(i32_1, i32_2);

    PointerType *ptr1 = m.get_pointer_type(i32_1);
    PointerType *ptr2 = m.get_pointer_type(i32_2);
    EXPECT_EQ(ptr1, ptr2);
}

TEST(Module, FunctionManagement)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f1 = m.create_function("func1", i32, {});
    Function *f2 = m.create_function("func2", i32, {});

    EXPECT_EQ(m.functions().size(), 2);
    EXPECT_EQ(m.functions()[0], f1);
    EXPECT_EQ(m.functions()[1], f2);
}

TEST(Constant, ConstantInt)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    ConstantInt *c1 = m.get_constant_int(i32, 42);
    ConstantInt *c2 = m.get_constant_int(i32, 42);

    EXPECT_EQ(c1->value(), 42);
    EXPECT_EQ(c1, c2); // should be the same object
}

TEST(InstructionSubclasses, PhiInst)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb1 = f->create_basic_block("bb1");
    BasicBlock *bb2 = f->create_basic_block("bb2");

    PhiInst *phi = PhiInst::create(i32, bb1);
    phi->add_incoming(m.get_constant_int(i32, 1), bb1);
    phi->add_incoming(m.get_constant_int(i32, 2), bb2);

    EXPECT_EQ(phi->num_incoming(), 2);
    auto v0 = phi->get_incoming_value(0);
    ConstantInt *c0 = dynamic_cast<ConstantInt *>(v0);
    EXPECT_EQ(c0->value(), 1);
    auto v1 = phi->get_incoming_value(1);
    ConstantInt *c1 = dynamic_cast<ConstantInt *>(v1);
    EXPECT_EQ(c1->value(), 2);

    EXPECT_EQ(phi->get_incoming_block(0), bb1);
    EXPECT_EQ(phi->get_incoming_block(1), bb2);
}

TEST(InstructionSubclasses, ICmpInst)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb = f->create_basic_block("bb");

    ConstantInt *c1 = m.get_constant_int(i32, 1);
    ConstantInt *c2 = m.get_constant_int(i32, 2);
    ICmpInst *icmp = ICmpInst::create(ICmpInst::Predicate::SLT, c1, c2, bb);

    EXPECT_EQ(icmp->predicate(), ICmpInst::Predicate::SLT);
    EXPECT_EQ(icmp->operand(0), c1);
    EXPECT_EQ(icmp->operand(1), c2);
}

TEST(InstructionSubclasses, MemoryOperations)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb = f->create_basic_block("bb");

    AllocaInst *alloca = AllocaInst::create(i32, bb);
    EXPECT_EQ(alloca->allocated_type(), i32);

    LoadInst *load = LoadInst::create(alloca, bb);
    EXPECT_EQ(load->pointer(), alloca);

    StoreInst *store = StoreInst::create(m.get_constant_int(i32, 42), alloca, bb);
    auto value = store->value();
    ConstantInt *c = dynamic_cast<ConstantInt *>(value);
    EXPECT_EQ(c->value(), 42);
    EXPECT_EQ(store->pointer(), alloca);
}

TEST(InstructionSubclasses, GEPInstruction)
{
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    ArrayType *arrayType = m.get_array_type(i32, 10);
    Function *f = m.create_function("func", i32, {});
    BasicBlock *bb = f->create_basic_block("bb");

    AllocaInst *alloca = AllocaInst::create(arrayType, bb);
    GetElementPtrInst *gep = GetElementPtrInst::create(alloca, {m.get_constant_int(i32, 5)}, bb);

    EXPECT_EQ(gep->base_pointer(), alloca);
    EXPECT_EQ(gep->indices().size(), 1);
    auto index = gep->indices()[0];
    ConstantInt *c = dynamic_cast<ConstantInt *>(index);
    EXPECT_EQ(c->value(), 5);
}

// Test BasicBlock instruction deletion mechanism
TEST(BasicBlockTest, InstructionErasure) {
    Module m;
    IntegerType *i32 = m.get_integer_type(32);
    Function *f = m.create_function("test_func", i32, {});
    BasicBlock *bb = f->create_basic_block("test_bb");
    
    // Create several instructions
    AllocaInst *alloca1 = AllocaInst::create(i32, bb, "alloca1");
    AllocaInst *alloca2 = AllocaInst::create(i32, bb, "alloca2"); 
    AllocaInst *alloca3 = AllocaInst::create(i32, bb, "alloca3");
    
    // Verify initial state - should have 3 instructions
    int count = 0;
    for (auto& inst : *bb) {
        count++;
        NOP(inst);
    }
    EXPECT_EQ(count, 3);
    
    // Verify linking: alloca1 -> alloca2 -> alloca3
    EXPECT_EQ(bb->first_instruction(), alloca1);
    EXPECT_EQ(bb->last_instruction(), alloca3);
    EXPECT_EQ(alloca1->next(), alloca2);
    EXPECT_EQ(alloca2->prev(), alloca1);
    EXPECT_EQ(alloca2->next(), alloca3);
    EXPECT_EQ(alloca3->prev(), alloca2);
    
    // Delete middle instruction
    bb->erase(alloca2);
    
    // Verify state after deletion - should have 2 instructions
    count = 0;
    for (auto& inst : *bb) {
        count++;
    }
    EXPECT_EQ(count, 2);
    
    // Verify linking: alloca1 -> alloca3 (alloca2 is gone)
    EXPECT_EQ(bb->first_instruction(), alloca1);
    EXPECT_EQ(bb->last_instruction(), alloca3);
    EXPECT_EQ(alloca1->next(), alloca3);
    EXPECT_EQ(alloca3->prev(), alloca1);
    
    // Delete first instruction
    bb->erase(alloca1);
    
    // Verify state - should have 1 instruction  
    count = 0;
    for (auto& inst : *bb) {
        count++;
    }
    EXPECT_EQ(count, 1);
    EXPECT_EQ(bb->first_instruction(), alloca3);
    EXPECT_EQ(bb->last_instruction(), alloca3);
    EXPECT_EQ(alloca3->next(), nullptr);
    EXPECT_EQ(alloca3->prev(), nullptr);
    
    // Delete last remaining instruction
    bb->erase(alloca3);
    
    // Verify empty state
    count = 0;
    for (auto& inst : *bb) {
        count++;
        NOP(inst);
    }
    EXPECT_EQ(count, 0);
    EXPECT_EQ(bb->first_instruction(), nullptr);
    EXPECT_EQ(bb->last_instruction(), nullptr);
}
