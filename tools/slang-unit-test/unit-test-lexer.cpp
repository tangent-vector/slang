// These tests check the tokens returned by `Lexer::lexToken`, including how the lexer
// continues after reporting an invalid character.

#include "compiler-core/slang-lexer.h"
#include "unit-test/slang-unit-test.h"

using namespace Slang;

SLANG_UNIT_TEST(lexerContinuesAfterEmbeddedNul, NoRenderApi)
{
    SLANG_UNUSED(unitTestContext);

    // The UTF-8 BOM tells `SourceFile` how to decode the bytes. Otherwise, the embedded NUL
    // can cause encoding detection to interpret the input as UTF-16.
    const char input[] = "\xEF\xBB\xBF"
                         "before\0after";
    SourceManager sourceManager;
    sourceManager.initialize(nullptr, nullptr);
    auto sourceFile = sourceManager.createSourceFileWithString(
        PathInfo::makeUnknown(),
        String(input, input + sizeof(input) - 1));
    auto sourceView = sourceManager.createSourceView(sourceFile, nullptr, SourceLoc());
    DiagnosticSink sink(&sourceManager, nullptr);
    MemoryArena arena(4096);
    Lexer lexer;
    lexer.initialize(sourceView, &sink, nullptr, &arena);

    const auto before = lexer.lexToken();
    SLANG_CHECK(before.type == TokenType::Identifier);
    SLANG_CHECK(before.getContent() == UnownedStringSlice("before"));

    const auto invalid = lexer.lexToken();
    SLANG_CHECK(invalid.type == TokenType::Invalid);
    SLANG_CHECK(invalid.getContent() == UnownedStringSlice("\0", 1));

    const auto after = lexer.lexToken();
    SLANG_CHECK(after.type == TokenType::Identifier);
    SLANG_CHECK(after.getContent() == UnownedStringSlice("after"));
    SLANG_CHECK(after.getLoc() == invalid.getLoc() + 1);

    SLANG_CHECK(lexer.lexToken().type == TokenType::EndOfFile);
    SLANG_CHECK(sink.getErrorCount() == 1);
}
