#include "imgui_login.h"

#include <imgui.h>
#include <cstring>
#include <cmath>

// ======================================================================
// ImGui Login Screen — Phase 14 (LLUI→ImGui migration, first panel)
//
// Self-contained login UI rendered via the overlay system.
// State is module-local (static); only one login panel instance exists.
// ======================================================================

// --- Internal state ---
static char       sUsername[128]  = {};
static char       sPassword[128]  = {};
static int        sGridIndex      = 0;  // SLGrid::Agni
static LoginState sState          = LoginState::Dismissed;  // Default hidden; ImGuiLogin_Init() shows it
static bool       sLoginClicked   = false;
static char       sStatusMessage[256] = {};
static bool       sStatusIsError  = false;
static float      sConnectTimer   = 0.0f;  // elapsed time since "Connecting..."
static bool       sSavePassword   = true;  // "Save Password" checkbox state

// Grid names for the combo box
static const char* sGridNames[] = {
    "Second Life (Agni)",
    "Second Life Beta (Aditi)"
};
static constexpr int sGridCount = 2;

void ImGuiLogin_Init() {
    memset(sUsername, 0, sizeof(sUsername));
    memset(sPassword, 0, sizeof(sPassword));
    sGridIndex     = 0;
    sState         = LoginState::Visible;
    sLoginClicked  = false;
    sConnectTimer  = 0.0f;
    memset(sStatusMessage, 0, sizeof(sStatusMessage));
    sStatusIsError = false;
}

static void drawBackground() {
    // Semi-transparent dark overlay behind the login window
    ImDrawList* bgDraw = ImGui::GetBackgroundDrawList();
    ImVec2 displaySize = ImGui::GetIO().DisplaySize;
    bgDraw->AddRectFilled(
        ImVec2(0.0f, 0.0f),
        displaySize,
        IM_COL32(10, 10, 15, 180)
    );
}

static void drawConnectingDots(float elapsed) {
    // Animated dots: "Connecting" -> "Connecting." -> "Connecting.." -> "Connecting..."
    int dotCount = static_cast<int>(fmodf(elapsed * 2.0f, 4.0f));
    char buf[32] = "Connecting";
    for (int i = 0; i < dotCount; i++) {
        size_t len = strlen(buf);
        if (len < sizeof(buf) - 1) {
            buf[len] = '.';
            buf[len + 1] = '\0';
        }
    }
    ImGui::TextUnformatted(buf);
}

bool ImGuiLogin_Render() {
    if (sState == LoginState::Dismissed) return false;

    sLoginClicked = false;

    // Draw background overlay
    drawBackground();

    ImGuiIO& io = ImGui::GetIO();
    ImVec2 displaySize = io.DisplaySize;

    // Window sizing
    const float windowWidth  = 420.0f;
    const float windowHeight = 340.0f;

    // Center the window
    ImGui::SetNextWindowPos(
        ImVec2(displaySize.x * 0.5f, displaySize.y * 0.5f),
        ImGuiCond_Always,
        ImVec2(0.5f, 0.5f)  // pivot: center
    );
    ImGui::SetNextWindowSize(ImVec2(windowWidth, windowHeight), ImGuiCond_Always);

    // Style adjustments for a clean, professional look
    ImGui::PushStyleVar(ImGuiStyleVar_WindowRounding, 8.0f);
    ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(28.0f, 24.0f));
    ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(10.0f, 8.0f));
    ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing, ImVec2(8.0f, 12.0f));
    ImGui::PushStyleVar(ImGuiStyleVar_FrameRounding, 4.0f);

    // Window background — slightly lighter than the overlay
    ImGui::PushStyleColor(ImGuiCol_WindowBg, ImVec4(0.12f, 0.12f, 0.16f, 0.97f));
    ImGui::PushStyleColor(ImGuiCol_TitleBg, ImVec4(0.10f, 0.10f, 0.14f, 1.0f));
    ImGui::PushStyleColor(ImGuiCol_TitleBgActive, ImVec4(0.14f, 0.14f, 0.20f, 1.0f));

    // Button colors — subtle blue accent
    ImGui::PushStyleColor(ImGuiCol_Button, ImVec4(0.20f, 0.35f, 0.60f, 1.0f));
    ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0.25f, 0.42f, 0.70f, 1.0f));
    ImGui::PushStyleColor(ImGuiCol_ButtonActive, ImVec4(0.18f, 0.30f, 0.55f, 1.0f));

    // Input field colors
    ImGui::PushStyleColor(ImGuiCol_FrameBg, ImVec4(0.08f, 0.08f, 0.10f, 1.0f));
    ImGui::PushStyleColor(ImGuiCol_FrameBgHovered, ImVec4(0.12f, 0.12f, 0.16f, 1.0f));
    ImGui::PushStyleColor(ImGuiCol_FrameBgActive, ImVec4(0.10f, 0.10f, 0.14f, 1.0f));

    ImGuiWindowFlags flags = ImGuiWindowFlags_NoResize
                           | ImGuiWindowFlags_NoMove
                           | ImGuiWindowFlags_NoCollapse
                           | ImGuiWindowFlags_NoSavedSettings;

    bool isConnecting = (sState == LoginState::Connecting);

    ImGui::Begin("Second Life Login", nullptr, flags);

    // Title area — large centered text
    {
        const char* title = "Second Life";
        ImVec2 titleSize = ImGui::CalcTextSize(title);
        float contentWidth = ImGui::GetContentRegionAvail().x;
        ImGui::SetCursorPosX(ImGui::GetCursorPosX() + (contentWidth - titleSize.x) * 0.5f);
        ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.85f, 0.85f, 0.90f, 1.0f));
        ImGui::TextUnformatted(title);
        ImGui::PopStyleColor();
    }

    ImGui::Spacing();
    ImGui::Separator();
    ImGui::Spacing();

    // Disable input fields while connecting
    if (isConnecting) {
        ImGui::BeginDisabled();
    }

    // Username field
    float fieldWidth = ImGui::GetContentRegionAvail().x;
    ImGui::SetNextItemWidth(fieldWidth);
    ImGui::InputTextWithHint("##username", "Username (e.g. Firstname Lastname)", sUsername, sizeof(sUsername));

    // Password field
    ImGui::SetNextItemWidth(fieldWidth);
    ImGui::InputTextWithHint("##password", "Password", sPassword, sizeof(sPassword),
                             ImGuiInputTextFlags_Password);

    // Grid selector
    ImGui::SetNextItemWidth(fieldWidth);
    ImGui::Combo("##grid", &sGridIndex, sGridNames, sGridCount);

    // Save password checkbox
    ImGui::Checkbox("Save password", &sSavePassword);

    ImGui::Spacing();

    // Login button — full width
    float buttonHeight = 36.0f;
    if (ImGui::Button("Log In", ImVec2(fieldWidth, buttonHeight))) {
        if (!isConnecting && strlen(sUsername) > 0 && strlen(sPassword) > 0) {
            sState = LoginState::Connecting;
            sLoginClicked = true;
            sConnectTimer = 0.0f;
            memset(sStatusMessage, 0, sizeof(sStatusMessage));
            sStatusIsError = false;
        } else if (strlen(sUsername) == 0 || strlen(sPassword) == 0) {
            ImGuiLogin_SetStatus("Please enter username and password.", true);
        }
    }

    // Handle Enter key to submit
    if (!isConnecting && ImGui::IsKeyPressed(ImGuiKey_Enter) &&
        strlen(sUsername) > 0 && strlen(sPassword) > 0) {
        sState = LoginState::Connecting;
        sLoginClicked = true;
        sConnectTimer = 0.0f;
        memset(sStatusMessage, 0, sizeof(sStatusMessage));
        sStatusIsError = false;
    }

    if (isConnecting) {
        ImGui::EndDisabled();
    }

    ImGui::Spacing();

    // Status area
    if (isConnecting) {
        sConnectTimer += io.DeltaTime;
        ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.6f, 0.75f, 1.0f, 1.0f));
        drawConnectingDots(sConnectTimer);
        ImGui::PopStyleColor();
    } else if (sStatusMessage[0] != '\0') {
        if (sStatusIsError) {
            ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(1.0f, 0.35f, 0.35f, 1.0f));
        } else {
            ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.6f, 0.8f, 0.6f, 1.0f));
        }
        ImGui::TextWrapped("%s", sStatusMessage);
        ImGui::PopStyleColor();
    }

    // Version / info text at the bottom
    {
        const char* version = "SL Vulkan Engine v0.12";
        ImVec2 versionSize = ImGui::CalcTextSize(version);
        float contentWidth = ImGui::GetContentRegionAvail().x;
        float cursorY = ImGui::GetWindowHeight() - ImGui::GetStyle().WindowPadding.y - versionSize.y;
        float currentY = ImGui::GetCursorPosY();
        if (cursorY > currentY) {
            ImGui::SetCursorPosY(cursorY);
        }
        ImGui::SetCursorPosX(ImGui::GetCursorPosX() + (contentWidth - versionSize.x) * 0.5f);
        ImGui::PushStyleColor(ImGuiCol_Text, ImVec4(0.4f, 0.4f, 0.45f, 1.0f));
        ImGui::TextUnformatted(version);
        ImGui::PopStyleColor();
    }

    ImGui::End();

    // Pop style colors (9 total)
    ImGui::PopStyleColor(9);
    // Pop style vars (5 total)
    ImGui::PopStyleVar(5);

    return sLoginClicked;
}

LoginState ImGuiLogin_GetState() {
    return sState;
}

bool ImGuiLogin_IsVisible() {
    return sState != LoginState::Dismissed;
}

bool ImGuiLogin_GetCredentials(LoginCredentials* out) {
    if (!out) return false;
    if (sState != LoginState::Connecting) return false;

    memset(out->username, 0, sizeof(out->username));
    memcpy(out->username, sUsername, sizeof(out->username) - 1);

    memset(out->password, 0, sizeof(out->password));
    memcpy(out->password, sPassword, sizeof(out->password) - 1);

    out->grid = static_cast<SLGrid>(sGridIndex);
    return true;
}

void ImGuiLogin_SetStatus(const char* message, bool isError) {
    if (message) {
        memset(sStatusMessage, 0, sizeof(sStatusMessage));
        memcpy(sStatusMessage, message, strlen(message) < sizeof(sStatusMessage) - 1
               ? strlen(message) : sizeof(sStatusMessage) - 1);
    } else {
        sStatusMessage[0] = '\0';
    }
    sStatusIsError = isError;

    // If setting an error, revert from Connecting back to Visible
    if (isError && sState == LoginState::Connecting) {
        sState = LoginState::Visible;
    }
}

void ImGuiLogin_Dismiss() {
    sState = LoginState::Dismissed;
}

void ImGuiLogin_Show() {
    sState = LoginState::Visible;
    sConnectTimer = 0.0f;
    memset(sStatusMessage, 0, sizeof(sStatusMessage));
    sStatusIsError = false;
}

void ImGuiLogin_SetUsername(const char* username) {
    if (username) {
        memset(sUsername, 0, sizeof(sUsername));
        size_t len = strlen(username);
        if (len >= sizeof(sUsername)) len = sizeof(sUsername) - 1;
        memcpy(sUsername, username, len);
    }
}

void ImGuiLogin_SetPassword(const char* password) {
    if (password) {
        memset(sPassword, 0, sizeof(sPassword));
        size_t len = strlen(password);
        if (len >= sizeof(sPassword)) len = sizeof(sPassword) - 1;
        memcpy(sPassword, password, len);
    }
}

void ImGuiLogin_SetGrid(SLGrid grid) {
    int idx = static_cast<int>(grid);
    if (idx >= 0 && idx < sGridCount) {
        sGridIndex = idx;
    }
}

bool ImGuiLogin_GetSavePassword() {
    return sSavePassword;
}

void ImGuiLogin_SetSavePassword(bool save) {
    sSavePassword = save;
}

void ImGuiLogin_TriggerLogin() {
    if (sState == LoginState::Visible && strlen(sUsername) > 0 && strlen(sPassword) > 0) {
        sState = LoginState::Connecting;
        sLoginClicked = true;
        sConnectTimer = 0.0f;
        memset(sStatusMessage, 0, sizeof(sStatusMessage));
        sStatusIsError = false;
    }
}
