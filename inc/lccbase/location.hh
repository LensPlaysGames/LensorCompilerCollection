#ifndef LCC_LOCATION_HH
#define LCC_LOCATION_HH

#include <hdronly/lcc/typedefs.hh>

#include <algorithm>

namespace lcc {
class Context;

/// A short decoded source location.
struct LocInfoShort {
    usz line{};
    usz col{};
};

/// A decoded source location.
struct LocInfo {
    usz line{};
    usz col{};
    const char* line_start{};
    const char* line_end{};

    constexpr operator LocInfoShort() const {
        return {line, col};
    }
};

/// A source range in a file.
struct Location {
    u32 pos{};
    u16 len{};

    /// Files are owned by the Context and identified with this number.
    // It is IMPERATIVE that this value is out-of-range when default
    // initialized.
    u16 file_id{(u16) -1};

    Location() = default;
    Location(u32 position, u16 length, u16 file_id_)
        : pos(position)
        , len(length)
        , file_id(file_id_) {}

    /// Create a new location that spans two locations.
    Location(Location a, Location b) {
        if (a.file_id != b.file_id) return;
        if (not a.is_valid() or not b.is_valid()) return;
        pos = std::min<u32>(a.pos, b.pos);
        len = u16(std::max<u32>(a.pos + a.len, b.pos + b.len) - pos);
        file_id = a.file_id;
    }

    // Return true if the given location is valid and points to the same file
    // position as this location.
    [[nodiscard]]
    auto equal_position(const Location other) const -> bool {
        return other.is_valid() and file_id == other.file_id and pos == other.pos;
    }

    auto operator==(const Location other) const -> bool {
        return equal_position(other) and len == other.len;
    }

    /// Seek to a source location.
    [[nodiscard]]
    auto seek(const Context* ctx) const -> LocInfo;

    /// Seek to a source location, but only return the line and column.
    [[nodiscard]]
    auto seek_line_column(const Context* ctx) const -> LocInfoShort;

    /// Check if the source location is seekable.
    [[nodiscard]]
    auto seekable(const Context* ctx) const -> bool;

    [[nodiscard]]
    auto is_valid() const -> bool { return len != 0; }

    // Get the length between two positions (offsets).
    //   "foo\nbar"
    // a: ^
    // b:      ^
    // result: "foo\n"
    // Note the later position points to a location that does not get included
    // in the final calculation.
    static auto length_from_two_offsets_exclusive(decltype(pos) a, decltype(pos) b) {
        if (a > b)
            std::swap(a, b);
        return b - a;
    }

    // Get the length between two positions (offsets).
    //   "foo\nbar"
    // a: ^
    // b:      ^
    // result: "foo\nb"
    static auto length_from_two_offsets_inclusive(decltype(pos) a, decltype(pos) b) {
        return 1 + length_from_two_offsets_exclusive(a, b);
    }

    // If either location is not seekable, always return false.
    static bool on_different_lines(
        const Context& context,
        const Location a,
        const Location b
    ) {
        if (a.seekable(&context) and b.seekable(&context)) {
            auto a_info = a.seek_line_column(&context);
            auto b_info = b.seek_line_column(&context);
            return a_info.line != b_info.line;
        }
        return false;
    }
};
} // namespace lcc

#endif // LCC_LOCATION_HH
