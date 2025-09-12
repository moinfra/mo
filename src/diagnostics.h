#pragma once

#include <string>
#include <vector>
#include <memory>

namespace diagnostics {

struct SourceLocation {
    std::string filename;
    unsigned line = 0;
    unsigned column = 0;
    
    SourceLocation() = default;
    SourceLocation(std::string file, unsigned l, unsigned c) 
        : filename(std::move(file)), line(l), column(c) {}
    
    std::string to_string() const {
        if (filename.empty()) return "";
        return filename + ":" + std::to_string(line) + ":" + std::to_string(column);
    }
};

enum class Severity {
    Error,
    Warning,
    Info,
    Note
};

struct Diagnostic {
    Severity severity;
    std::string message;
    SourceLocation location;
    
    Diagnostic(Severity sev, std::string msg, SourceLocation loc = {})
        : severity(sev), message(std::move(msg)), location(std::move(loc)) {}
    
    std::string to_string() const {
        std::string severity_str;
        switch (severity) {
            case Severity::Error:   severity_str = "error"; break;
            case Severity::Warning: severity_str = "warning"; break;
            case Severity::Info:    severity_str = "info"; break;
            case Severity::Note:    severity_str = "note"; break;
        }
        
        if (location.filename.empty()) {
            return severity_str + ": " + message;
        }
        return location.to_string() + ": " + severity_str + ": " + message;
    }
};

class DiagnosticsEngine {
private:
    std::vector<Diagnostic> diagnostics_;
    std::string current_filename_;
    unsigned error_count_ = 0;
    unsigned warning_count_ = 0;
    
public:
    void set_current_file(const std::string& filename) {
        current_filename_ = filename;
    }
    
    void add_error(const std::string& message, SourceLocation location = {}) {
        if (location.filename.empty()) {
            location.filename = current_filename_;
        }
        diagnostics_.emplace_back(Severity::Error, message, location);
        error_count_++;
    }
    
    void add_warning(const std::string& message, SourceLocation location = {}) {
        if (location.filename.empty()) {
            location.filename = current_filename_;
        }
        diagnostics_.emplace_back(Severity::Warning, message, location);
        warning_count_++;
    }
    
    void add_info(const std::string& message, SourceLocation location = {}) {
        if (location.filename.empty()) {
            location.filename = current_filename_;
        }
        diagnostics_.emplace_back(Severity::Info, message, location);
    }
    
    void add_note(const std::string& message, SourceLocation location = {}) {
        if (location.filename.empty()) {
            location.filename = current_filename_;
        }
        diagnostics_.emplace_back(Severity::Note, message, location);
    }
    
    bool has_errors() const { return error_count_ > 0; }
    bool has_warnings() const { return warning_count_ > 0; }
    
    unsigned error_count() const { return error_count_; }
    unsigned warning_count() const { return warning_count_; }
    
    const std::vector<Diagnostic>& diagnostics() const { return diagnostics_; }
    
    void print_all() const {
        for (const auto& diag : diagnostics_) {
            fprintf(stderr, "%s\n", diag.to_string().c_str());
        }
        
        if (error_count_ > 0 || warning_count_ > 0) {
            fprintf(stderr, "\nTotal: %u error(s), %u warning(s)\n", 
                    error_count_, warning_count_);
        }
    }
    
    void clear() {
        diagnostics_.clear();
        error_count_ = 0;
        warning_count_ = 0;
    }
};

} // namespace diagnostics