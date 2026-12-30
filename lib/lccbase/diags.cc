#include <lccbase/diags.hh>

#include <lcc/utils/colours.hh>
#include <lcc/utils/macros.hh>

#include <lccbase/assert.hh>
#include <lccbase/context.hh>
#include <lccbase/platform.hh>

#include <algorithm>
#include <cstdlib>
#include <filesystem>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

/// ===========================================================================
///  Diagnostics.
/// ===========================================================================
using Kind = lcc::Diag::Kind;

namespace {
// "foo\nbar" -> "foo\nbar"
// "foo\r\n\r\rbar" -> "foo\r\n\r\rbar"
// "foo\r\n\r\r" -> "foo"
// "foo\r\n\r\n" -> "foo"
// "foo\n\n\n" -> "foo"
constexpr auto RemoveTrailingNewlinesFrom(std::string& s) {
    while (s.size() and (s.back() == '\n' or s.back() == '\r'))
        s.pop_back();
}

void ReplaceAllWithin(
    std::string& str,
    std::string_view from,
    std::string_view to
) {
    if (from.empty()) return;
    for (lcc::usz i = 0; i = str.find(from, i), i != std::string::npos; i += to.length())
        str.replace(i, from.length(), to);
}

constexpr auto NumberWidth(
    lcc::usz number,
    lcc::usz base = 10
) -> lcc::usz {
    return number == 0
             ? 1
             : lcc::usz(
                   std::log(number) / std::log(base) + 1
               );
}

/// Get the colour of a diagnostic.
constexpr auto KindColour(lcc::Diag::Kind kind) -> lcc::Colour {
    switch (kind) {
        using enum lcc::Colour;
        case Kind::ICError: return Magenta;
        case Kind::Warning: return Yellow;
        case Kind::Note: return Green;

        case Kind::FError:
        case Kind::Error:
            return Red;

        default:
            return Reset;
    }
}

/// Get the name of a diagnostic.
constexpr auto Name(lcc::Diag::Kind kind) -> std::string_view {
    switch (kind) {
        case Kind::ICError: return "Internal Compiler Error";
        case Kind::FError: return "Fatal Error";
        case Kind::Error: return "Error";
        case Kind::Warning: return "Warning";
        case Kind::Note: return "Note";
        default: return "Diagnostic";
    }
}
} // namespace

void lcc::Diag::HandleFatalErrors() {
    // Print backtrace, if requested.
    if (context and context->option_diag_backtrace())
        lcc::platform::PrintBacktrace();

    // Exit on internal compiler error (ICE).
    if (kind == Kind::ICError) {
        lcc::platform::PrintBacktrace();
        std::exit(ICE_EXIT_CODE);
    }

    // Also exit on any fatal error.
    if (kind == Kind::FError)
        std::exit(FATAL_EXIT_CODE);
}

/// Print a diagnostic with no (valid) location info.
void lcc::Diag::PrintDiagWithoutLocation() {
    using enum lcc::Colour;
    Colours C(ShouldUseColour());

    /// Print the message.
    fmt::print(
        stderr,
        "{}{}{}: {}",
        C(Bold),
        C(KindColour(kind)),
        Name(kind),
        C(Reset)
    );
    fmt::print(stderr, "{}\n", message);
    HandleFatalErrors();
}

auto lcc::Diag::ShouldUseColour() const -> bool {
    if (context) return context->option_use_colour();
    return lcc::platform::StderrIsTerminal();
}

lcc::Diag::Diag(
    Context* context_,
    Kind kind_,
    Location where_,
    std::string id_,
    std::string message_
)
    : kind(kind_)
    , context(context_)
    , where(where_)
    , id(std::move(id_))
    , message(std::move(message_)) {
    LCC_ASSERT(context);
    // Keep track of diagnostic.
    context_->report_diagnostic(*this);
}

lcc::Diag::~Diag() { print(); }

constexpr auto named_link(std::string_view uri, std::string_view name) -> std::string {
    return fmt::format("\033]8;;{}\033\\{}\033]8;;\033\\", uri, name);
}

auto file_link(const lcc::fs::path& path) -> std::string {
    return named_link(
        fmt::format("file://{}", lcc::fs::absolute(path).string()),
        lcc::fs::relative(path).string()
    );
}

namespace lcc::detail {
struct LineRanges {
    std::string before{};
    std::string range{};
    std::string after{};
};
auto LocationLineRange(const Context& context, Location where) -> LineRanges {
    // FIXME: Should this bubble the error up? Be an assert?
    if (not where.seekable(&context)) return {};

    // Get the line number, column number, and line data.
    const auto [line, col, start, end] = where.seek(&context);

    // Confidence Boost
    LCC_ASSERT(start and end and (end >= start));

    // Split the line into everything before the range, the range itself, and
    // everything after.
    std::string before(start, col);
    std::string range(start + col, where.len);
    std::string after(
        std::min(
            start + col + where.len,
            end
        ),
        end
    );

    // Replace tabs with spaces. We need to do this *after* splitting because
    // this invalidates the offsets.
    ReplaceAllWithin(before, "\t", "    ");
    ReplaceAllWithin(range, "\t", "    ");
    ReplaceAllWithin(after, "\t", "    ");

    // If diagnostic points to the end of a line, insert a space to highlight.
    if (range.back() == '\n') range.back() = ' ';
    RemoveTrailingNewlinesFrom(after);

    return LineRanges{before, range, after};
};
} // namespace lcc::detail

static void print_current_line_number_padded(lcc::usz current_line, lcc::usz total_width) {
    using namespace lcc;
    for (usz j = NumberWidth(current_line); j <= total_width; ++j)
        fmt::print(stderr, " ");
    fmt::print(stderr, "{} | ", current_line);
}

lcc::usz lcc::Diag::PrintLinesAndGetMaximumLineNumberWidth(lcc::usz line, const std::string& before, const std::string& range, const std::string& after) {
    using enum Colour;
    Colours C(ShouldUseColour());

    const usz span_line_count = usz(rgs::distance(vws::split(before + range + after, '\n')));
    const usz total_width = NumberWidth(line + span_line_count);
    usz cur_line = line;

    // TODO<2026-12-30>: More elegant way to do this
    for (const auto [i, rest] : vws::enumerate(vws::split(before, '\n'))) {
        if (i != 0) {
            fmt::print(stderr, "\n");
            ++cur_line;
        }
        print_current_line_number_padded(cur_line, total_width);
        fmt::print(stderr, "{}", rgs::to<std::string>(rest));
    }

    for (const auto [i, rest] : vws::enumerate(vws::split(range, '\n'))) {
        if (i != 0) {
            fmt::print(stderr, "\n");
            ++cur_line;
            print_current_line_number_padded(cur_line, total_width);
        }
        fmt::print(stderr, "{}{}{}{}", C(Bold), C(KindColour(kind)), rgs::to<std::string>(rest), C(Reset));
    }

    for (const auto [i, rest] : vws::enumerate(vws::split(after, '\n'))) {
        if (i != 0) {
            fmt::print(stderr, "\n");
            ++cur_line;
            print_current_line_number_padded(cur_line, total_width);
        }
        fmt::print(stderr, "{}", rgs::to<std::string>(rest));
    }

    fmt::print(stderr, "\n");

    return total_width;
}

void lcc::Diag::print() {
    using enum Colour;

    // If this diagnostic is suppressed, do nothing.
    if (kind == Kind::None)
        return;

    // TODO: Check context for if id is suppressed

    // If the diagnostic is an error, set the error flag.
    if (context and kind == Kind::Error)
        context->set_error();

    // If all diagnostics are suppressed, do nothing.
    if (context and context->diagnostics_are_suppressed())
        return;

    // Don’t print the same diagnostic twice.
    defer { kind = Kind::None; };

    // Print attached diagnostics to be printed before this one.
    for (auto& [diag, print_before] : attached)
        if (print_before)
            diag.print();

    // Diagnostics to be printed after this one will be printed later.
    defer {
        for (auto& [diag, print_before] : attached) {
            if (not print_before)
                diag.print();
        }

        // Not necessary but it may help conserve storage.
        attached.clear();
    };

    // If there is no context, then there is also no location info.
    if (not context) {
        PrintDiagWithoutLocation();
        return;
    }

    LCC_ASSERT(context);

    // If the location is invalid, either because the specified file does not
    // exist, its position is out of bounds or 0, or its length is 0, then we
    // skip printing the location.
    Colours C(ShouldUseColour());
    const auto& fs = context->files();
    if (not where.seekable(context)) {
        // Even if the location is invalid, print the file name if we can.
        if (where.file_id < fs.size()) {
            const auto& file = *fs[where.file_id].get();
            fmt::print(stderr, "{}{}: ", C(Bold), file.path().string());
        }

        // Print the message.
        PrintDiagWithoutLocation();
        return;
    }

    // If the location is valid, get the line, line number, and column number.
    const auto [line, col, line_start, line_end] = where.seek(context);

    bool location_is_multiline{false};

    for (auto* it = line_start; it < line_end - 1; ++it) {
        if (*it == '\n') {
            location_is_multiline = true;
            break;
        }
    }

    auto [before, range, after]
        = detail::LocationLineRange(*context, where);

    // Print the file name, line number, and column number.
    const auto& file = *fs[where.file_id].get();
    fmt::print(stderr, "{}{}:{}:{}: ", C(Bold), fs::relative(file.path()).string(), line, col);
    // fmt::print(stderr, "{}{}:{}:{}: ", C(Bold), file_link(file.path()), line, col);

    // Print the diagnostic name and message.
    // TODO: If message is multiple lines, format it a little differently to
    // be a little more understandable.
    std::vector<usz> message_newline_offsets{};
    for (usz i = 0; i < message.size(); ++i)
        if (message.at(i) == '\n') message_newline_offsets.push_back(i);

    if (not message_newline_offsets.empty()) {
        // Print message prefix
        fmt::print(stderr, "{}{}:{} ", C(KindColour(kind)), Name(kind), C(Reset));

        usz printed_offset = 0;
        for (auto newline_offset : message_newline_offsets) {
            // Do indentation for continuing lines, but only if the lines don't begin
            // with their own indentation already.
            if (printed_offset != 0 and message.at(printed_offset) != ' ')
                fmt::print(stderr, "    ");
            fmt::print(
                stderr,
                "{}",
                std::string_view(
                    message.begin() + isz(printed_offset),
                    message.begin() + isz(newline_offset) + 1
                )
            );
            printed_offset = newline_offset + 1;
        }
        // Last part of format without a trailing newline.
        if (not message.ends_with('\n')) {
            if (message.at(printed_offset) != ' ') fmt::print(stderr, "    ");
            fmt::print(
                stderr,
                "{}\n",
                std::string_view(
                    message.begin() + isz(printed_offset),
                    message.end()
                )
            );
        }
    } else {
        fmt::print(
            stderr,
            "{}{}: {}{} [{}{}{}]\n",
            C(KindColour(kind)),
            Name(kind),
            C(Reset),
            message,
            C(KindColour(kind)),
            id,
            C(Reset)
        );
    }

    // Determine the number of digits in the line number.
    auto digits = NumberWidth(line);

    // Print the line up to the start of the location, the range in the right
    // colour, and the rest of the line.
    if (not location_is_multiline) {
        fmt::print(stderr, " {} | {}", line, before);
        fmt::print(stderr, "{}{}{}{}", C(Bold), C(KindColour(kind)), range, C(Reset));
        fmt::print(stderr, "{}\n", after);

        // Underline the range.
        // We first pad the line based on the number of digits in the line number
        // and append more spaces to line us up with the range.
        for (usz i = 0; i < digits + before.size() + sizeof("  | ") - 1; ++i)
            fmt::print(stderr, " ");

        // Finally, print the underline itself.
        fmt::print(stderr, "{}{}", C(Bold), C(KindColour(kind)));
        for (usz i = 0; i < range.size(); ++i) fmt::print(stderr, "{}", DIAG_UNDERLINE_CHAR);
        fmt::print(stderr, "{}\n", C(Reset));
    } else {
        // Special printer for multiline locations
        digits = PrintLinesAndGetMaximumLineNumberWidth(line, before, range, after);

        // TODO: Multiline location underline calculation
    }

    // Print fixes
    // TODO: It may be cool to emit a .diff file that could be applied with
    // `patch` by the user such that the diagnostic is removed.
    if (fixes.size()) {
        fmt::print(stderr, "To get rid of this diagnostic, you could apply the following edits\n");
        for (auto fix : fixes) {
            if (not fix.location.seekable(context)) continue;
            switch (fix.kind) {
                case Fix::Kind::INVALID:
                case Fix::Kind::COUNT:
                    continue;
                // foo.g:1:0:
                //  1 | return 69: (: in red)
                //               ; (; in green)
                case Fix::Kind::REPLACE: {
                    const auto [replace_line, replace_col] = fix.location.seek_line_column(context);
                    const auto [replace_before, replace_range, replace_after]
                        = detail::LocationLineRange(*context, fix.location);

                    // Print the source text that should be replaced.

                    // Print the line up to the start of the location, the range in the right
                    // colour, and the rest of the line.
                    fmt::print(stderr, " {} | {}", replace_line, replace_before);
                    fmt::print(stderr, "{}{}{}", C(Colour::BoldRed), replace_range, C(Reset));
                    fmt::print(stderr, "{}\n", replace_after);

                    // Print the replacement text.

                    // We first pad the line based on the number of digits in the line number
                    // and append more spaces to line us up with the range.
                    for (usz i = 0; i < digits + before.size() + sizeof("  | ") - 1; ++i)
                        fmt::print(stderr, " ");

                    // Finally, print the replacement text itself.
                    fmt::print(stderr, "{}{}{}\n", C(Colour::BoldGreen), fix.text, C(Reset));
                } break;
                // foo.g:1:0:
                //  1 | return 69; (; in green)
                case Fix::Kind::INSERT: {
                    // Get the line number, column number, and line data.
                    const auto [insert_line, insert_col]
                        = fix.location.seek_line_column(context);
                    const auto [insert_before, insert_range, insert_after]
                        = detail::LocationLineRange(*context, fix.location);

                    // Print the line before the inserted text
                    fmt::print(stderr, " {} | {}", insert_line, insert_before);
                    fmt::print(stderr, "{}{}{}", C(BoldGreen), fix.text, C(Reset));
                    fmt::print(stderr, "{}{}\n", insert_range, insert_after);

                    // We first pad the line based on the number of digits in the line number
                    // and append more spaces to line us up with the range.
                    fmt::print(
                        stderr,
                        "{:{}}",
                        "",
                        digits + insert_before.size() + sizeof("  | ") - 1
                    );

                    // Finally, print the underline itself.
                    fmt::print(stderr, "{}", C(Bold));
                    for (usz i = 0; i < insert_range.size(); ++i)
                        fmt::print(stderr, "{}", FIXIT_UNDERLINE_CHAR);
                    fmt::print(stderr, "{}\n", C(Reset));
                } break;
            }
        }
    }

    // Handle fatal errors.
    HandleFatalErrors();
}

void lcc::Diag::print_attached() {
    for (auto& [diag, print_before] : attached)
        if (print_before)
            diag.print();

    for (auto& [diag, print_before] : attached)
        if (not print_before)
            diag.print();

    attached.clear();
}
