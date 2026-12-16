#pragma once

#include <cstdint>

// ======================================================================
// ImGui Login Screen — Phase 14 (LLUI→ImGui migration, first panel)
//
// Provides a self-contained login window rendered via ImGui.
// Integrates into the existing overlay system render path.
// ======================================================================

// Grid options for Second Life login
enum class SLGrid : int {
    Agni  = 0,  // Second Life (production)
    Aditi = 1,  // Second Life Beta (testing)
    Count
};

// Credentials returned when the user clicks "Log In"
struct LoginCredentials {
    char username[128];
    char password[128];
    SLGrid grid;
};

// Login panel state (read-only query)
enum class LoginState : int {
    Visible,        // Showing the login form
    Connecting,     // User clicked login, "Connecting..." shown
    Dismissed       // Login panel hidden (credentials consumed)
};

// Initialize the login panel (sets visible, clears fields)
void ImGuiLogin_Init();

// Render the login panel. Call between ImGui::NewFrame() and ImGui::Render().
// Returns true if the user just clicked "Log In" this frame.
bool ImGuiLogin_Render();

// Query current state
LoginState ImGuiLogin_GetState();
bool       ImGuiLogin_IsVisible();

// Retrieve credentials after login was clicked.
// Returns false if no login has been submitted.
bool ImGuiLogin_GetCredentials(LoginCredentials* out);

// Set a status/error message displayed on the login panel
void ImGuiLogin_SetStatus(const char* message, bool isError = false);

// Dismiss the login panel (e.g., after successful authentication)
void ImGuiLogin_Dismiss();

// Show the login panel again (e.g., after disconnect)
void ImGuiLogin_Show();

// Pre-populate fields (call before first render to restore saved credentials)
void ImGuiLogin_SetUsername(const char* username);
void ImGuiLogin_SetPassword(const char* password);
void ImGuiLogin_SetGrid(SLGrid grid);

// Save password checkbox state
bool ImGuiLogin_GetSavePassword();
void ImGuiLogin_SetSavePassword(bool save);

// Programmatic login trigger (auto-login support)
void ImGuiLogin_TriggerLogin();
