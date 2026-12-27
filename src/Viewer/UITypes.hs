{-# LANGUAGE DeriveGeneric #-}
-- | Declarative UI command/event types for ImGui integration.
-- Commands are serialized to C structs and dispatched by the engine.
-- Events flow back from ImGui interactions.
module Viewer.UITypes
  ( -- * Command types
    UICmd(..)
  , KitOp(..)
  , UICmdRaw(..)
    -- * Event types
  , UIEvent(..)
  , UIEventRaw(..)
    -- * Command type constants
  , uiBeginWindow, uiEndWindow, uiText, uiButton
  , uiSliderFloat, uiCheckbox, uiSeparator
  , uiTreePush, uiTreePop, uiInputText
  , uiComboBegin, uiComboItem, uiComboEnd
  , uiSameLine, uiColorText, uiProgressBar
    -- * New widget type constants (Phase 1A)
  , uiTabBarBegin, uiTabBarEnd, uiTabItem, uiTabItemEnd
  , uiMenuBarBegin, uiMenuBarEnd, uiMenuBegin, uiMenuEnd, uiMenuItem
  , uiTooltip
  , uiTableBegin, uiTableNextCol, uiTableEnd
  , uiSetWindowPos, uiSetWindowSize
  , uiIndent, uiUnindent
  , uiSetScrollY
  , uiBeginChild, uiEndChild
  , uiDrawRectFilled, uiDrawCircleFilled, uiDrawLine
  , uiInputTextPersist, uiInputPassword
  , uiMapClickArea
  , uiColorButton
  , uiSelectableText
  , uiDrawImage
  , uiHSplitter, uiVSplitter
  , uiSetCursorPos, uiPushFont, uiPopFont
  , uiColorButtonSized, uiDrawRectFilledRounded, uiSpacer
  , uiFloatWindow
  , uiDrawTextAt
  , uiTextCont
  , uiAnchorBottomFloor
  , uiLookHint
  , uiDragArea, uiPicture, uiPictureButton
    -- * Event type constants
  , evtButtonClicked, evtSliderChanged, evtCheckboxToggled
  , evtButtonRightClicked
  , evtTreeToggled, evtTextChanged, evtComboSelected
  , evtMenuItemClicked, evtTabChanged
  , evtMapDoubleClicked
  , evtMapScrolled
  , evtSplitterDragged
  , evtTabClosed
  , evtButtonDoubleClicked
  , evtPanelDroppedOnCorner
  , evtDragArea
    -- * Marshalling
  , cmdToRaw
  , cmdsToRaws
  , rawToEvent
    -- * Text budgeting
  , uiTextByteBudget
  , uiTextGatherCap
  , truncText
  , utf8Slices
  , chunkForUI
  , uiTextFull
  , uiTextFullWith
  , uiPreview
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word
import Foreign
import Foreign.C.String
import Foreign.C.Types
import GHC.Generics (Generic)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | Shared component operations. Append-only wire order, opcode 58.
data KitOp = KitStyleBegin | KitStyleEnd | KitToolbarBegin | KitToolbarEnd | KitSearchField | KitTabsBegin | KitTabsEnd | KitTab | KitBodyBegin | KitBodyEnd | KitListBegin | KitListEnd | KitListHeading | KitDetailBegin | KitDetailEnd | KitRow | KitDetailIdentity | KitIdentityUsername | KitIdentityInitials | KitMetaLabel | KitMetaValue | KitButton | KitText | KitActionsBegin | KitFooterBegin | KitFooterEnd | KitFooterLabel | KitStatusBegin | KitStatusEnd | KitStatusText | KitStatusButton | KitStatusSeparator | KitChoiceBegin | KitChoiceItem | KitChoiceEnd | KitDisabledButton | KitHeaderMeta | KitPagerBegin | KitBroadcastBegin | KitBroadcastEnd | KitLevelMeter | KitBroadcastState | KitBroadcastBadgeBegin | KitBroadcastBadgeEnd | KitBroadcastSetupBegin | KitBroadcastSetupEnd | KitBroadcastMeta | KitBroadcastWindowSize | KitBroadcastSection | KitBroadcastPin | KitNavQuiet
  -- [SUITE] OpenSuite window (Viewer.Suite.Render; MENU_SPEC_r1 rules 1-21). Appended: every op above keeps its
  -- number. Payload contract (f1 f2 f3 = the Kit floats; fields in the text are split on U+001F):
  --   SuiteBegin f1 scale | SuiteEnd | SuitePlate f1 w f2 h f3 kind (0 card, 1 honest bar, 2 top bar), drawn at
  --   the cursor, no item | SuiteInk f1 role (0 body 1 muted 2 title 3 section caps 4 dim 5 accent) | SuiteInkPop |
  --   SuiteButton id, label[\US line \US note], f1 w (0 = auto) f2 h f3 kind (0 small 1 big 2 newcomer 3 quiet
  --   4 link) + 16 greyed + 32 pressed + 64 centred on the cursor x | SuiteTile id, icon \US chip \US label \US
  --   line, f1 w f2 h f3 16 greyed + 128 mono chip + 256 live icon | SuiteCardIcon text icon, f1 size, f3 live |
  --   SuiteSwitch id, label \US line \US chip, f1 w f2 h f3 on | SuiteMark f1 size | SuiteThemePicker id base,
  --   labels, f1 selected (click = id + index) | SuitePersona text texture id (decimal, empty = frame only), f1
  --   size | SuiteCaption text (U+001E toggles bold), f1 width to centre in | SuiteToast text, f1 centre x f2 y |
  --   SuiteMore (last inside the scrolling body child; no payload, no item): while the child has more below, a
  --   short fade over its bottom edge + a down chevron by the scrollbar, so a cut row reads as "scroll".
  | KitSuiteBegin | KitSuiteEnd | KitSuitePlate | KitSuiteInk | KitSuiteInkPop | KitSuiteButton | KitSuiteTile
  | KitSuiteCardIcon | KitSuiteSwitch | KitSuiteMark | KitSuiteThemePicker | KitSuitePersona | KitSuiteCaption
  | KitSuiteToast | KitSuiteMore
  -- [SHAPE] a slider row of the window "My avatar" (engine/ui_shape_slider.h, Viewer.GUI.AvatarWindow): id = the
  --   first of three, text name \US low end \US high end, f1 the number now, f2 the saved one (0..100), f3 1 changed
  --   2 locked. Events: id SliderChanged while it moves, id+1 SliderChanged at the end of a drag or typed, id+2
  --   ButtonClicked = back to the saved number. f3 4 = a button that is held: text its words, f1 what we believe
  --   (1 held), f2 width; id SliderChanged 1 / 0 when that is not so.
  | KitShapeSlider
  deriving (Show, Eq, Enum, Bounded)

-- | High-level UI command ADT (pure, QC-testable)
data UICmd
  = Kit !KitOp !Word32 !Text !Float !Float !Float
  | BeginWindow  !Text
  | BeginWindowClose !Word32 !Text  -- id (fires ButtonClicked on X click), title
  | EndWindow
  | UIText       !Text
  -- Hanging outdent: line 1 continues beside whatever precedes it; every wrapped
  -- line restarts at the panel's left margin. Separate constructor so plain UIText
  -- keeps byte-identical serialization (f[0]=0 -> engine's ordinary wrap path).
  | UITextHang   !Text
  | Button       !Word32 !Text
  | ButtonToolbar !Word32 !Text !Bool -- bottom-bar button; Bool = its panel is open (quiet tinted fill + accent underline, engine mode 5)
  | ListRow      !Word32 !Text !Bool -- theme row; same click ID, selected state
  -- Compact: sized to the text's own line height instead of default FramePadding.
  -- For per-row buttons in a scrolling log, where a full-height button is wasted
  -- vertical space. Separate constructor so plain Button stays byte-identical.
  | ButtonCompact !Word32 !Text
  -- Wrap-aware: before drawing, the engine preflights the button's full width
  -- (label + 2*FramePadding) against the remaining content width and starts a
  -- NEW LINE when it would not fit. This is the exact mechanism ColorTextAtomic
  -- already uses for labels, lifted to buttons, so a button ROW collapses onto a
  -- second/third row instead of clipping when the panel is narrowed (yeuph
  -- 2026-09-13: "the buttons themselves also need to collapse to a second
  -- vertical row when the horizontal width isn't enough").
  --
  -- Why the engine and not Haskell: the fit test needs CalcTextSize under the
  -- live font/UI scale and the window's LIVE content width. Haskell knows
  -- neither for a dockable, user-resizable panel. Wire-compatible — it is the
  -- ordinary uiButton opcode with the previously-always-zero f[3] as the flag,
  -- so every existing Button/ButtonCompact/ButtonSized stays byte-identical.
  | ButtonWrap   !Word32 !Text
  | ButtonRow    !Word32 !Text       -- one row of a list or tree: a Button (same id, same events) that a theme with rows draws flat and full width (engine mode 6)
  | ButtonStrip !Int                 -- the next n buttons (Button, ColorButton) are one row of tabs or filters: a theme with strips lays one plate under them
    -- Never put this or MainAction between a multi-line text box and its "SameLine, Button": the box looks exactly two
    -- commands ahead to leave room for that button.
  | MainAction                       -- the next button is what this window is for: raised in a theme that has two kinds of buttons
  | ButtonWaiting !Word32 !Text !Bool -- a button that does not count yet: greyed, takes no click. Same place and
                                     -- size as Button (False) or ButtonWrap (True). uiButton with f[1] = 1
  | ColorButtonWrap !Word32 !Text !Float !Float !Float -- same color-button opcode; opt-in width preflight
  | TextButton !Word32 !Text !Float !Float !Float -- clickable text, RGB, no plate
  -- Deliberately sized action button.  Kept as an opt-in constructor so the
  -- hundreds of ordinary buttons retain ImGui's automatic sizing.
  | ButtonSized  !Word32 !Text !Float !Float -- id label width height
  | SliderFloat  !Word32 !Text !Float !Float !Float   -- id label val min max
  -- Same slider opcode with the previously-always-zero f[3] as a flag: the value
  -- reads "-2.0 dB" instead of "-2.000". Every existing SliderFloat stays byte-identical.
  | SliderFloatDb !Word32 !Text !Float !Float !Float  -- id label val min max
  -- Same opcode, f[3]=2: integer readout ("10", not "10.000"); the engine's format makes a drag step by 1.
  | SliderFloatInt !Word32 !Text !Float !Float !Float -- id label val min max
  -- Same opcode, f[3]=3: a distance on a logarithmic scale, so that the near end gets the room. It reads "12 m", but moves
  -- without steps: SliderChanged carries the exact value (12.34).
  -- A label that starts with ## shows no text.
  | SliderFloatMetres !Word32 !Text !Float !Float !Float -- id label val min max
  | Checkbox     !Word32 !Text !Bool
  | Separator
  | TreePush     !Word32 !Text
  | TreePop
  | InputText    !Word32 !Text
  | InputTextMulti !Word32 !Text !Float  -- #1b id text maxRows (>=2 => auto-grow multiline InputTextMultiline; single uiInputText opcode, flag in f0)
  | InputTextChat !Word32 !Text !Float  -- id text maxRows; reclaim focus after Enter submits
  | ComboBegin   !Word32 !Text !Int
  -- The text is the PREVIEW (the current value, shown inside the box), no side label, full width. Same
  -- uiComboBegin opcode with the previously-always-zero f[1] as the flag, so every ComboBegin stays
  -- byte-identical (and keeps its side label over an empty box).
  | ComboBeginPreview !Word32 !Text !Int
  | ComboItem   !Word32 !Text !Int !Bool  -- id label itemIndex isSelected
  | ComboEnd
  | SameLine
  | SameLineAt !Float              -- SameLine with absolute X position
  | ColorText    !Text !Float !Float !Float   -- text r g b
  -- Keep the complete label on one line.  If it does not fit after a preceding
  -- item, the engine moves the complete label to the next line before drawing.
  | ColorTextAtomic !Text !Float !Float !Float -- text r g b
  -- As ColorTextAtomic, but the engine draws THIS colour: the theme's text remap is
  -- skipped (raw f[3] = 2). The caller picks a shade per theme that reads on it.
  | ColorTextAtomicExact !Text !Float !Float !Float -- text r g b
  | ProgressBar  !Float !Text                 -- fraction overlayText
  -- Phase 1A widgets (enum 17+)
  | TabBarBegin  !Word32 !Text               -- id label
  | TabBarEnd
  | TabItem      !Word32 !Text !Bool         -- id label selected
  -- Opt-IN closable variant: draws ImGui's X and emits TabClosed. Opt-in so every
  -- existing TabItem stays bit-identical (they pass f[1]=0 and the engine still
  -- passes p_open=nullptr, exactly as before).
  | TabItemClosable !Word32 !Text !Bool      -- id label selected
  | TabItemEnd
  | MenuBarBegin
  | MenuBarEnd
  | MenuBegin    !Text                       -- label
  | MenuEnd
  | MenuItem     !Word32 !Text !Bool         -- id label enabled
  | Tooltip      !Text
  | TableBegin   !Word32 !Text !Int          -- id label numColumns
  | TableNextCol
  | TableEnd
  | SetWindowPos !Float !Float               -- x y (FirstUseEver: a position saved in the layout file wins — draggable)
  | CenterWindowOnAppearance                  -- viewport center, first appearance only
  | FitWindowToContentAt !Float !Float !Float !Float -- x y viewport width height; auto-fit + clamp.
                                              -- y < 0: stack under the previous fit window (else at -y);
                                              -- a SetWindowSizeAlways w 0 right after it pins the width
  | FitToastAt !Float !Float !Float !Float    -- FitWindowToContentAt for a toast: kept in the work band,
                                              -- an overflow pile shows each title bar, newest in front
  | FitWindowCentredAt !Float !Float !Float !Float -- cx cy viewport width height: FitWindowToContentAt with
                                              -- (cx, cy) the window's CENTRE (measured size), clamped on-screen;
                                              -- never stacks; a SetWindowSizeAlways w 0 right after it pins the width
  | SetWindowSize !Float !Float              -- w h (FirstUseEver: a size saved in the layout file wins — resizable)
  | SetWindowSizeOnAppearance !Float !Float  -- w h on each open, then user-resizable
  -- S3 (2026-11-04): the window's MINIMUM size. A narrower size saved in the layout file grows to it,
  -- a larger one the owner chose stands. The engine caps it to the work band; a docked window ignores
  -- it, and a quarter-dock slot strips it (the slot rect owns the size).
  | SetWindowMinSize !Float !Float           -- w h (0 = no minimum on that axis)
  | SetWindowPosAlways !Float !Float         -- x y (Always — fixed HUD)
  | SetWindowSizeAlways !Float !Float        -- w h (Always — fixed HUD)
  | Indent
  | Unindent
  | SetScrollY   !Float                      -- scroll to bottom = -1 (FLT_MAX)
  -- Stay pinned to the bottom of the CURRENT child while the view is already
  -- there; do nothing once the user has scrolled up by more than a line, and
  -- re-arm by itself when they scroll back down. Emit it once per frame at the
  -- END of a message list (after the last line, before EndChild). Same opcode as
  -- SetScrollY with the previously-always-zero f[1] as the mode flag, so every
  -- existing SetScrollY stays byte-identical.
  | ScrollFollowBottom
  | BeginChild   !Text !Float !Float !Bool  -- label width height border
  | BeginChildSpaced !Text !Float !Float !Bool !Float -- label width height border; vertical item-spacing multiplier
  | EndChild
  -- Draw primitives (enum 37+) — uses ImGui window draw list
  | DrawRectFilled !Float !Float !Float !Float !Float !Float !Float  -- x y w h r g b
  | DrawCircleFilled !Float !Float !Float !Float !Float !Float       -- cx cy radius r g b
  | DrawLine !Float !Float !Float !Float !Float !Float !Float        -- x1 y1 x2 y2 r g b
  -- world name tag centered at screenX/Y; text behind panels. 3rd Float = font-size
  -- MULTIPLIER on the current ImGui font (0 = engine's historical 1.5x default, which
  -- is name-tag size step 4). See Viewer.AvatarPrefs.nameTagFontScale.
  | DrawTextAt !Float !Float !Float !Text
  -- Persistent inputs (enum 40+) — for login form
  | InputTextPersist !Word32 !Text !Float    -- id label width (0=auto)
  | InputPassword    !Word32 !Text !Float    -- id label width (0=auto)
  -- Interactive regions (enum 42+)
  | MapClickArea     !Word32 !Float !Float   -- id width height (invisible, detects double-click)
  | ColorButton      !Word32 !Text !Float !Float !Float  -- id label r g b (tinted button)
  -- Selectable text (enum 45) — read-only with Ctrl+C selection
  | SelectableText   !Word32 !Text !Float !Float        -- id text width height (0=auto)
  -- Image draw (enum 46) — draws texture via ImGui draw list
  | DrawImage        !Word64 !Float !Float !Float !Float  -- imguiTexId x y w h
  -- Splitter widgets (enum 47-48) — draggable dividers
  | HSplitter       !Word32 !Float !Float                -- id value thickness (horizontal bar, drag up/down)
  | VSplitter       !Word32 !Float !Float                -- id value thickness (vertical bar, drag left/right)
  -- Layout/typography primitives.  These stay declarative: Haskell describes
  -- the frame, while the renderer remains the only ImGui caller.
  | SetCursorPos    !Float !Float                        -- window-local x y
  | PushFont        !Float !Bool                         -- pixel size, semibold
  | PopFont
  | ColorButtonSized !Word32 !Text !Float !Float !Float !Float !Float
      -- id label r g b width height
  | ColorButtonSizedTxt !Word32 !Text !Float !Float !Float !Float !Float !Float !Float !Float
      -- id label  plate r g b  LABEL r g b  width height (owner 09-27: coloured letters on a themed plate;
      -- same opcode, the label colour rides in the previously-always-zero f[3] as packed RGB + 1)
  | DrawRectFilledRounded !Float !Float !Float !Float !Float !Float !Float !Float
      -- x y w h r g b rounding
  | Spacer          !Float                               -- vertical pixels
  -- Native ImGui placement request.  Consumed before the matching BeginWindow
  -- in the next submitted frame, so it affects the actual dock node.
  --
  -- DockWindow (opcode 55) was REMOVED 2026-09-14: a corner cannot be expressed
  -- as an ImGui dock node (ImGui merges away a split whose other half is empty),
  -- so every corner request through it became the full-height edge rail.  Corner
  -- slots are owned by Panels.applyDock -- a quarter rect on a FLOATING window --
  -- and FloatWindow is how a panel gets detached to receive one.  The opcode
  -- number stays reserved in renderer_c_api.h.
  | FloatWindow     !Text                                 -- remove window from its ImGui dock node
  -- BOTTOM-DOCK FLOOR (owner 12-05, alpha 5): marks the NEXT BeginWindow. Every frame the engine
  -- puts that window's bottom on the screen's bottom edge, or on the toolbar island's top when its
  -- x-span overlaps the island, while its bottom sits on either floor; a window dragged off the
  -- floor is left alone. Sent every frame for the bottom corner slots (DockBL / DockBR).
  | AnchorBottomFloor
  -- A place to turn something with the mouse (enum 71): an invisible item at the cursor, any number in a window.
  -- It answers DragAreaMoved, and ButtonDoubleClicked with its id for a double click of the left button. While the
  -- mouse is over it the wheel is its own and the window does not scroll; only a scroll that was under way before goes on
  -- until the wheel has rested for 0.7 s. To turn a picture: Picture, SetCursorPos back to the picture's corner, DragArea
  -- of the same size.
  | DragArea        !Word32 !Float !Float                 -- id width height
  -- Pictures the viewer draws itself (enum 72, 73): the pixels go into a slot with Renderer.FFI.rendererUiPictureSet,
  -- these show the slot at the cursor, so they scroll and clip like any item (DrawImage counts from the corner of the
  -- window and does not). An empty slot is a plain box of the same size. The button answers ButtonClicked.
  | Picture         !Word32 !Float !Float                 -- slot width height
  | PictureButton   !Word32 !Word32 !Float !Float !Bool   -- id slot width height picked (a rim)
  deriving (Show, Eq)

-- | C-compatible raw command struct (160 bytes)
-- Matches UICommand_C in renderer_c_api.h
data UICmdRaw = UICmdRaw
  { crType :: !Word32
  , crId   :: !Word32
  , crF    :: !(Float, Float, Float, Float)
  , crText :: !BS.ByteString   -- max 128 bytes (null-terminated)
  } deriving (Show, Eq)

-- | High-level UI event ADT
data UIEvent
  = ButtonClicked    !Word32
  | SliderChanged    !Word32 !Float
  | CheckboxToggled  !Word32 !Bool
  | TreeToggled      !Word32 !Bool
  | TextChanged      !Word32
  | ComboSelected    !Word32 !Int
  | MenuItemClicked  !Word32
  | TabChanged       !Word32 !Int   -- id, tab index
  | MapDoubleClicked !Word32 !Float !Float  -- id, relativeX, relativeY
  | MapScrolled      !Word32 !Float        -- id, scrollDelta (positive = zoom in)
  | SplitterDragged  !Word32 !Float        -- id, delta (pixels)
  | ButtonRightClicked !Word32 !Float !Float  -- id, mouseX, mouseY
  | TabClosed        !Word32               -- id (X clicked on a closable tab)
  -- Left double-click on a Button (fires IN ADDITION to the ButtonClicked
  -- pair the same gesture emits; a surface that wants double-click ONLY simply
  -- leaves that id unbound for ButtonClicked).
  | ButtonDoubleClicked !Word32            -- id
  -- QUARTER-DOCK DRAG (2026-09-14): a panel window was dropped on one of the
  -- four gold corner wedges the engine draws while a panel is being dragged.
  --
  -- Carries the panel's WINDOW ID (its close/toggle id — resolve with
  -- 'panelNameFromToggleId') and the wire slot (0=TL 1=BL 2=TR 3=BR, see
  -- 'Viewer.GUI.PanelState.dockSlotFromWire').  The id rather than the title,
  -- because 'UIEvent_C' has no text field and a new string-getter export cannot
  -- be linked by a viewer built against an engine import library that predates
  -- it.  Every dockable panel is a 'CloseWindow' spec, so it always has one.
  | PanelDroppedOnCorner !Word32 !Int      -- panel window id, wire slot 0..3
  -- A DragArea: how far the mouse went since the last frame while a button holds the area (px, right and down
  -- positive), steps of the wheel over it (up positive), and that button (0 left, 1 right). Only when something moved;
  -- all of them together are exactly the way from the press to the release.
  | DragAreaMoved !Word32 !Float !Float !Float !Int   -- id, dx, dy, wheel, button
  deriving (Show, Eq)

-- | C-compatible raw event struct (24 bytes)
-- Matches UIEvent_C in renderer_c_api.h
data UIEventRaw = UIEventRaw
  { erType :: !Word32
  , erId   :: !Word32
  , erF    :: !(Float, Float, Float, Float)
  } deriving (Show, Eq)

-- Command type constants (match C enum)
uiBeginWindow, uiEndWindow, uiText, uiButton :: Word32
uiSliderFloat, uiCheckbox, uiSeparator :: Word32
uiTreePush, uiTreePop, uiInputText :: Word32
uiComboBegin, uiComboItem, uiComboEnd :: Word32
uiSameLine, uiColorText, uiProgressBar :: Word32
uiBeginWindow = 1
uiEndWindow   = 2
uiText        = 3
uiButton      = 4
uiSliderFloat = 5
uiCheckbox    = 6
uiSeparator   = 7
uiTreePush    = 8
uiTreePop     = 9
uiInputText   = 10
uiComboBegin  = 11
uiComboItem   = 12
uiComboEnd    = 13
uiSameLine    = 14
uiColorText   = 15
uiProgressBar = 16

-- Phase 1A widget constants (17-33)
uiTabBarBegin, uiTabBarEnd, uiTabItem, uiTabItemEnd :: Word32
uiMenuBarBegin, uiMenuBarEnd, uiMenuBegin, uiMenuEnd, uiMenuItem :: Word32
uiTooltip :: Word32
uiTableBegin, uiTableNextCol, uiTableEnd :: Word32
uiSetWindowPos, uiSetWindowSize :: Word32
uiIndent, uiUnindent :: Word32
uiSetScrollY :: Word32
uiTabBarBegin  = 17
uiTabBarEnd    = 18
uiTabItem      = 19
uiTabItemEnd   = 20
uiMenuBarBegin = 21
uiMenuBarEnd   = 22
uiMenuBegin    = 23
uiMenuEnd      = 24
uiMenuItem     = 25
uiTooltip      = 26
uiTableBegin   = 27
uiTableNextCol = 28
uiTableEnd     = 29
uiSetWindowPos  = 30
uiSetWindowSize = 31
uiIndent        = 32
uiUnindent      = 33
uiSetScrollY    = 34
uiBeginChild, uiEndChild :: Word32
uiBeginChild    = 35
uiEndChild      = 36
uiDrawRectFilled, uiDrawCircleFilled, uiDrawLine :: Word32
uiDrawRectFilled    = 37
uiDrawCircleFilled  = 38
uiDrawLine          = 39
uiInputTextPersist, uiInputPassword :: Word32
uiInputTextPersist  = 40
uiInputPassword     = 41
uiMapClickArea :: Word32
uiMapClickArea      = 42
uiColorButton :: Word32
uiColorButton       = 43
uiSelectableText :: Word32
uiSelectableText    = 45
uiDrawImage :: Word32
uiDrawImage         = 46
uiHSplitter, uiVSplitter :: Word32
uiHSplitter         = 47
uiVSplitter         = 48
uiSetCursorPos, uiPushFont, uiPopFont :: Word32
uiColorButtonSized, uiDrawRectFilledRounded, uiSpacer :: Word32
uiSetCursorPos           = 49
uiPushFont               = 50
uiPopFont                = 51
uiColorButtonSized       = 52
uiDrawRectFilledRounded  = 53
uiSpacer                 = 54
-- 55 (UI_DOCK_WINDOW) is RETIRED and deliberately not defined here — see the
-- FloatWindow note on the UICmd constructor. The number stays reserved.
uiFloatWindow :: Word32
uiFloatWindow       = 56

uiDrawTextAt :: Word32
uiDrawTextAt        = 57   -- #8 in-world name tag (screen-space foreground text)

-- | UI_TEXT_CONT: the next whole-character slice of the text command before it. Emitted
-- only by 'cmdsToRaws' when a 'UIText' / 'UITextHang' / 'ColorText' / 'ColorTextAtomic'
-- is over 'uiTextByteBudget' bytes; the engine joins the head and its CONTs into one
-- buffer and draws ONE item. A CONT the engine finds with no head right before it is
-- ignored (never drawn).
uiTextCont :: Word32
uiTextCont          = 59
-- UI_ANCHOR_BOTTOM_FLOOR: see 'AnchorBottomFloor'. No payload.
uiAnchorBottomFloor :: Word32
uiAnchorBottomFloor = 60
-- UI_LOOK_HINT: see 'ButtonStrip' and 'MainAction'.
uiLookHint :: Word32
uiLookHint = 61

-- 61..70 are left out: other branches use them (2026-12-22).
uiDragArea, uiPicture, uiPictureButton :: Word32
uiDragArea          = 71   -- f0 f1 = size
uiPicture           = 72   -- f0 = slot, f1 f2 = size
uiPictureButton     = 73   -- the same, f3 = 1: picked

-- Event type constants (match C enum)
evtButtonClicked, evtSliderChanged, evtCheckboxToggled :: Word32
evtTreeToggled, evtTextChanged, evtComboSelected :: Word32
evtButtonClicked   = 1
evtSliderChanged   = 2
evtCheckboxToggled = 3
evtTreeToggled     = 4
evtTextChanged     = 5
evtComboSelected   = 6
evtMenuItemClicked = 7
evtTabChanged      = 8
evtMapDoubleClicked :: Word32
evtMapDoubleClicked = 9
evtSplitterDragged :: Word32
evtSplitterDragged  = 10
evtButtonRightClicked :: Word32
evtButtonRightClicked = 11
evtMapScrolled :: Word32
evtMapScrolled = 12
-- ADD, not a remap: closing a tab is a new outcome, not a re-encoding of one.
evtTabClosed :: Word32
evtTabClosed = 13
-- ADD (2026-09-13): a LEFT double-click on any Button. Emitted alongside — never
-- instead of — the two EVT_BUTTON_CLICKED the same gesture produces, exactly as
-- EVT_BUTTON_RIGHT_CLICKED is emitted alongside hover. Follows the established
-- EVT_MAP_DOUBLE_CLICKED pattern (engine calls ImGui::IsMouseDoubleClicked, so
-- the OS double-click interval governs, not a Haskell-side timer).
evtButtonDoubleClicked :: Word32
evtButtonDoubleClicked = 14
-- ADD (2026-09-14): a panel window was dropped on one of the four gold corner
-- wedges drawn by the engine while a panel is being dragged. .id = the panel's
-- window id, f[0] = the wire slot (0=TL 1=BL 2=TR 3=BR). Native EDGE
-- drag-docking is untouched and emits nothing, exactly as before.
evtPanelDroppedOnCorner :: Word32
evtPanelDroppedOnCorner = 15
-- ADD (2026-12-22): a 'DragArea' was pulled, or the wheel turned over it. 16..18 are left out: other branches use them.
evtDragArea :: Word32
evtDragArea = 19

-- | The usable payload of 'UICmdRaw''s text field, in BYTES.
--
-- This is a HARD STRUCTURAL LIMIT, not a policy: 'UICmdRaw' marshals to a fixed
-- @char[128]@ (see its Storable instance, @sizeOf = 152@), so 127 bytes plus a
-- NUL is all that crosses the FFI. Anything longer is silently lost — there is
-- no error, no truncation marker, and no event.
uiTextByteBudget :: Int
uiTextByteBudget = 127

-- | Truncate text to at most 'uiTextByteBudget' bytes (leaving room for the NUL), cut at
-- the last WHOLE UTF-8 character that fits, so a label never ends in a broken sequence.
--
-- This is the LABEL path (buttons, rows, titles, Kit). Free text never reaches it:
-- 'cmdsToRaws' sends a long 'UIText' / 'UITextHang' / 'ColorText' / 'ColorTextAtomic'
-- whole, as a head command plus UI_TEXT_CONT slices.
truncText :: Text -> BS.ByteString
truncText t = utf8Prefix uiTextByteBudget (TE.encodeUtf8 t)

-- | The longest prefix of valid UTF-8 @bs@ that is at most @n@ bytes and ends on a whole
-- character: at the cut, back off over continuation bytes (@10xxxxxx@).
utf8Prefix :: Int -> BS.ByteString -> BS.ByteString
utf8Prefix n bs
  | BS.length bs <= n = bs
  | otherwise         = BS.take (back n) bs
  where
    back k | k > 0 && BS.index bs k .&. 0xC0 == 0x80 = back (k - 1)
           | otherwise                               = k

-- | Split valid UTF-8 into whole-character slices of at most 'uiTextByteBudget' bytes.
-- Lossless: @BS.concat (utf8Slices bs) == bs@. Unlike 'chunkForUI' it never drops the
-- space at a break, because the engine joins the slices back into one string before it
-- wraps; the slices are transport, not lines.
utf8Slices :: BS.ByteString -> [BS.ByteString]
utf8Slices bs
  | BS.null bs = []
  | otherwise  = s : utf8Slices (BS.drop (BS.length s) bs)
  where
    p = utf8Prefix uiTextByteBudget bs
    s = if BS.null p then BS.take 1 bs else p   -- only on invalid UTF-8: never stall

-- | Hard cap on one joined text item, in bytes, including the "..." overflow marker. The
-- marshaller cuts here (whole characters + "...") and the engine's gather buffer enforces
-- the same cap again, so server text can never grow a buffer without bound.
uiTextGatherCap :: Int
uiTextGatherCap = 65536

-- | Split text into pieces that each survive 'truncText' intact.
--
-- Budgets in BYTES, not characters, because emoji and non-ASCII names are
-- multi-byte under UTF-8 — a 127-CHARACTER line can be well over 127 bytes, and
-- the naive char-count version of this loses the tail on exactly the messages
-- people notice. Breaks at a space when one is available in the budget window;
-- a single word longer than the budget is hard-split rather than dropped.
--
-- Never splits a UTF-8 sequence: chunks are built up character-by-character.
chunkForUI :: Text -> [Text]
chunkForUI t
  | T.null t                        = [t]
  | utf8Len t <= uiTextByteBudget   = [t]
  | otherwise                       = go t
  where
    utf8Len = BS.length . TE.encodeUtf8
    charBytes c = utf8Len (T.singleton c)
    -- Greedily take as many whole characters as fit the byte budget.
    takeBudget :: Text -> (Text, Text)
    takeBudget src = T.splitAt (countFit 0 0 (T.unpack src)) src
      where
        countFit _    n []     = n
        countFit used n (c:cs)
          | used + charBytes c > uiTextByteBudget = n
          | otherwise = countFit (used + charBytes c) (n + 1) cs
    go rest
      | T.null rest                      = []
      | utf8Len rest <= uiTextByteBudget = [rest]
      | otherwise =
          let (headChunk, tailRest) = takeBudget rest
              -- Prefer breaking at the last space inside the budget window.
              (chunk, leftover) =
                let (beforeSp, _) = T.breakOnEnd (T.singleton ' ') headChunk
                    candidate     = T.dropWhileEnd (== ' ') beforeSp
                -- The candidate is empty when the budget window holds nothing but
                -- spaces (e.g. a run-on of leading indentation); hard-splitting
                -- there avoids emitting a blank line. Every branch consumes at
                -- least one character, so this always terminates.
                in if T.null beforeSp || T.null candidate
                     then (headChunk, tailRest)   -- no usable space: hard split
                     else ( candidate
                          , T.drop (T.length beforeSp) headChunk <> tailRest )
          in chunk : go (T.dropWhile (== ' ') leftover)

-- | Free text a user or the grid can make long (a parcel description, a toast body): ONE
-- 'UIText' per author line, each line WHOLE. Blank lines stay as @UIText ""@ (the author's
-- paragraph gap). A line over 127 bytes crosses the FFI as head + UI_TEXT_CONT slices
-- ('cmdsToRaws') and the engine draws it as one wrapped item, so the only line breaks on
-- screen are the author's and the wrap's (2026-12-04: no more forced break every 127 B).
-- Text with no newline is exactly @[UIText t]@.
uiTextFull :: Text -> [UICmd]
uiTextFull = uiTextFullWith UIText

-- | 'uiTextFull' with the item chosen by the caller, e.g. @\\c -> ColorText c r g b@ for a
-- coloured body. Same lines; only the constructor differs.
uiTextFullWith :: (Text -> UICmd) -> Text -> [UICmd]
uiTextFullWith item t
  | not (T.any (== '\n') t) = [item t]
  | otherwise = map (item . T.dropWhileEnd (== '\r')) (T.lines t)

-- | A one-line LIST preview of free text, at most @n@ BYTES (keep @n@ <= 'uiTextByteBudget'
-- minus any prefix): the first line only, cut on a whole-character boundary (never inside a
-- UTF-8 sequence), ending in an ellipsis (3 bytes, counted in @n@) when anything was dropped.
-- Text that already fits on one line is returned unchanged. A DETAIL view uses 'uiTextFull'.
uiPreview :: Int -> Text -> Text
uiPreview n t
  | not cut   = firstLine
  | otherwise = T.dropWhileEnd (== ' ') (fitBytes (n - utf8Len ellipsis) firstLine) <> ellipsis
  where
    (firstLine0, restLines) = T.break (== '\n') t
    firstLine = T.dropWhileEnd (== '\r') firstLine0
    cut       = utf8Len firstLine > n || not (T.null (T.strip restLines))
    ellipsis  = T.singleton '\x2026'
    utf8Len   = BS.length . TE.encodeUtf8
    charBytes = utf8Len . T.singleton
    -- Greedily take as many whole characters as fit the byte budget.
    fitBytes budget src = T.take (go 0 0 (T.unpack src)) src
      where
        go _    k []     = k
        go used k (c:cs)
          | used + charBytes c > budget = k
          | otherwise = go (used + charBytes c) (k + 1) cs

-- | Convert 0.0-1.0 float to 0-255 byte
toByte :: Float -> Word8
toByte f = round (max 0 (min 1 f) * 255)

-- | Convert high-level command to raw C struct
-- Text is CUT at 127 B here ('truncText'): every production submit must cross via 'cmdsToRaws'.
cmdToRaw :: UICmd -> UICmdRaw
cmdToRaw (Kit op wid label a b c) = UICmdRaw 58 wid (fromIntegral (fromEnum op),a,b,c) (truncText (head (chunkForUI label)))
cmdToRaw (BeginWindow t)         = UICmdRaw uiBeginWindow 0 (0,0,0,0) (truncText t)
cmdToRaw (BeginWindowClose i t)  = UICmdRaw uiBeginWindow i (0,0,0,0) (truncText t)
cmdToRaw EndWindow               = UICmdRaw uiEndWindow   0 (0,0,0,0) BS.empty
cmdToRaw (UIText t)              = UICmdRaw uiText        0 (0,0,0,0) (truncText t)
cmdToRaw (UITextHang t)          = UICmdRaw uiText        0 (1,0,0,0) (truncText t)
cmdToRaw (ListRow i t selected) = UICmdRaw uiButton i (4,0,0,if selected then 1 else 0) (truncText t)
cmdToRaw (Button i t)            = UICmdRaw uiButton      i (0,0,0,0) (truncText t)
-- Mode 5 carries the selected flag in f[1], never f[3] (f[3] > 0.5 on a plate button = WRAP-AWARE in the engine).
cmdToRaw (ButtonStrip n)       = UICmdRaw uiLookHint    0 (0,fromIntegral n,0,0) BS.empty
cmdToRaw MainAction            = UICmdRaw uiLookHint    0 (1,0,0,0) BS.empty
cmdToRaw (ButtonRow i t)       = UICmdRaw uiButton      i (6,0,0,0) (truncText t)
cmdToRaw (ButtonToolbar i t sel) = UICmdRaw uiButton      i (5,if sel then 1 else 0,0,0) (truncText t)
cmdToRaw (ButtonCompact i t)     = UICmdRaw uiButton      i (1,0,0,0) (truncText t)
cmdToRaw (ButtonWrap i t)        = UICmdRaw uiButton      i (0,0,0,1) (truncText t)
cmdToRaw (ButtonWaiting i t wraps) = UICmdRaw uiButton    i (0,1,0,if wraps then 1 else 0) (truncText t)
cmdToRaw (TextButton i t r g b)  = UICmdRaw uiButton      i (3,r,g,b) (truncText t)
cmdToRaw (ButtonSized i t w h)   = UICmdRaw uiButton      i (2,w,h,0) (truncText t)
cmdToRaw (SliderFloat i t v lo hi) = UICmdRaw uiSliderFloat i (v,lo,hi,0) (truncText t)
cmdToRaw (SliderFloatDb i t v lo hi) = UICmdRaw uiSliderFloat i (v,lo,hi,1) (truncText t)
cmdToRaw (SliderFloatInt i t v lo hi) = UICmdRaw uiSliderFloat i (v,lo,hi,2) (truncText t)
cmdToRaw (SliderFloatMetres i t v lo hi) = UICmdRaw uiSliderFloat i (v,lo,hi,3) (truncText t)
cmdToRaw (Checkbox i t v)        = UICmdRaw uiCheckbox    i (if v then 1 else 0,0,0,0) (truncText t)
cmdToRaw Separator               = UICmdRaw uiSeparator   0 (0,0,0,0) BS.empty
cmdToRaw (TreePush i t)          = UICmdRaw uiTreePush    i (0,0,0,0) (truncText t)
cmdToRaw TreePop                 = UICmdRaw uiTreePop     0 (0,0,0,0) BS.empty
cmdToRaw (InputText i t)         = UICmdRaw uiInputText   i (0,0,0,0) (truncText t)
cmdToRaw (InputTextMulti i t rows) = UICmdRaw uiInputText i (rows,0,0,0) (truncText t)  -- #1b f0=maxRows
cmdToRaw (InputTextChat i t rows) = UICmdRaw uiInputText i (rows,1,0,0) (truncText t)  -- f1=keep focus after submit
cmdToRaw (ComboBegin i t idx)    = UICmdRaw uiComboBegin  i (fromIntegral idx,0,0,0) (truncText t)
cmdToRaw (ComboBeginPreview i t idx) = UICmdRaw uiComboBegin i (fromIntegral idx,1,0,0) (truncText t)
cmdToRaw (ComboItem i t idx sel) = UICmdRaw uiComboItem   i (fromIntegral idx, if sel then 1 else 0,0,0) (truncText t)
cmdToRaw ComboEnd                = UICmdRaw uiComboEnd    0 (0,0,0,0) BS.empty
cmdToRaw SameLine                = UICmdRaw uiSameLine    0 (0,0,0,0) BS.empty
cmdToRaw (SameLineAt x)          = UICmdRaw uiSameLine    0 (x,0,0,0) BS.empty
cmdToRaw (ColorText t r g b)     = UICmdRaw uiColorText   0 (r,g,b,0) (truncText t)
cmdToRaw (ColorTextAtomic t r g b) = UICmdRaw uiColorText 0 (r,g,b,1) (truncText t)
cmdToRaw (ColorTextAtomicExact t r g b) = UICmdRaw uiColorText 0 (r,g,b,2) (truncText t)
cmdToRaw (ProgressBar frac t)    = UICmdRaw uiProgressBar 0 (frac,0,0,0) (truncText t)
-- Phase 1A widgets
cmdToRaw (TabBarBegin i t)       = UICmdRaw uiTabBarBegin  i (0,0,0,0) (truncText t)
cmdToRaw TabBarEnd               = UICmdRaw uiTabBarEnd    0 (0,0,0,0) BS.empty
cmdToRaw (TabItem i t sel)       = UICmdRaw uiTabItem      i (if sel then 1 else 0,0,0,0) (truncText t)
cmdToRaw (TabItemClosable i t sel) = UICmdRaw uiTabItem    i (if sel then 1 else 0,1,0,0) (truncText t)
cmdToRaw TabItemEnd              = UICmdRaw uiTabItemEnd   0 (0,0,0,0) BS.empty
cmdToRaw MenuBarBegin            = UICmdRaw uiMenuBarBegin 0 (0,0,0,0) BS.empty
cmdToRaw MenuBarEnd              = UICmdRaw uiMenuBarEnd   0 (0,0,0,0) BS.empty
cmdToRaw (MenuBegin t)           = UICmdRaw uiMenuBegin    0 (0,0,0,0) (truncText t)
cmdToRaw MenuEnd                 = UICmdRaw uiMenuEnd      0 (0,0,0,0) BS.empty
cmdToRaw (MenuItem i t en)       = UICmdRaw uiMenuItem     i (if en then 1 else 0,0,0,0) (truncText t)
cmdToRaw (Tooltip t)             = UICmdRaw uiTooltip      0 (0,0,0,0) (truncText t)
cmdToRaw (TableBegin i t cols)   = UICmdRaw uiTableBegin   i (fromIntegral cols,0,0,0) (truncText t)
cmdToRaw TableNextCol            = UICmdRaw uiTableNextCol 0 (0,0,0,0) BS.empty
cmdToRaw TableEnd                = UICmdRaw uiTableEnd     0 (0,0,0,0) BS.empty
cmdToRaw (SetWindowPos x y)        = UICmdRaw uiSetWindowPos  0 (x,y,0,0) BS.empty
cmdToRaw CenterWindowOnAppearance  = UICmdRaw uiSetWindowPos  0 (0,0,0,1) BS.empty
cmdToRaw (FitWindowToContentAt x y w h) = UICmdRaw uiSetWindowPos 1 (x,y,w,h) BS.empty
cmdToRaw (FitToastAt x y w h)      = UICmdRaw uiSetWindowPos  2 (x,y,w,h) BS.empty
cmdToRaw (FitWindowCentredAt x y w h) = UICmdRaw uiSetWindowPos 3 (x,y,w,h) BS.empty
cmdToRaw (SetWindowSize w h)       = UICmdRaw uiSetWindowSize 0 (w,h,0,0) BS.empty
cmdToRaw (SetWindowPosAlways x y)  = UICmdRaw uiSetWindowPos  0 (x,y,1,0) BS.empty
cmdToRaw (SetWindowSizeAlways w h) = UICmdRaw uiSetWindowSize 0 (w,h,1,0) BS.empty
cmdToRaw (SetWindowSizeOnAppearance w h) = UICmdRaw uiSetWindowSize 0 (w,h,2,0) BS.empty
cmdToRaw (SetWindowMinSize w h)    = UICmdRaw uiSetWindowSize 0 (w,h,3,0) BS.empty
cmdToRaw Indent                  = UICmdRaw uiIndent       0 (0,0,0,0) BS.empty
cmdToRaw Unindent                = UICmdRaw uiUnindent     0 (0,0,0,0) BS.empty
cmdToRaw (SetScrollY y)          = UICmdRaw uiSetScrollY   0 (y,0,0,0) BS.empty
cmdToRaw ScrollFollowBottom      = UICmdRaw uiSetScrollY   0 (0,1,0,0) BS.empty
cmdToRaw (BeginChild t w h bdr) = UICmdRaw uiBeginChild   0 (w,h,if bdr then 1 else 0,0) (truncText t)
cmdToRaw (BeginChildSpaced t w h bdr spacing) =
  UICmdRaw uiBeginChild 0 (w,h,if bdr then 1 else 0,spacing) (truncText t)
cmdToRaw EndChild                = UICmdRaw uiEndChild     0 (0,0,0,0) BS.empty
-- Draw primitives: pack color as 3 bytes in text field
cmdToRaw (DrawRectFilled x y w h r g b) =
  UICmdRaw uiDrawRectFilled 0 (x,y,w,h) (BS.pack [toByte r, toByte g, toByte b])
cmdToRaw (DrawCircleFilled cx cy rad r g b) =
  UICmdRaw uiDrawCircleFilled 0 (cx,cy,rad,0) (BS.pack [toByte r, toByte g, toByte b])
cmdToRaw (DrawLine x1 y1 x2 y2 r g b) =
  UICmdRaw uiDrawLine 0 (x1,y1,x2,y2) (BS.pack [toByte r, toByte g, toByte b])
cmdToRaw (DrawTextAt x y s t)    = UICmdRaw uiDrawTextAt 0 (x,y,s,0) (truncText t)
-- Persistent inputs for login form
cmdToRaw (InputTextPersist i t w) = UICmdRaw uiInputTextPersist i (w,0,0,0) (truncText t)
cmdToRaw (InputPassword i t w)    = UICmdRaw uiInputPassword    i (w,0,0,0) (truncText t)
cmdToRaw (MapClickArea i w h)     = UICmdRaw uiMapClickArea     i (w,h,0,0) BS.empty
cmdToRaw (ColorButton i t r g b) = UICmdRaw uiColorButton      i (r,g,b,0) (truncText t)
cmdToRaw (ColorButtonWrap i t r g b) = UICmdRaw uiColorButton      i (r,g,b,1) (truncText t)
cmdToRaw (SelectableText i t w h) = UICmdRaw uiSelectableText  i (w,h,0,0) (truncText t)
-- Image draw: pack ImGui texture ID (Word64) as 8 bytes in text field
cmdToRaw (DrawImage texId x y w h) =
  let b0 = fromIntegral (texId)           :: Word8
      b1 = fromIntegral (texId `shiftR` 8)  :: Word8
      b2 = fromIntegral (texId `shiftR` 16) :: Word8
      b3 = fromIntegral (texId `shiftR` 24) :: Word8
      b4 = fromIntegral (texId `shiftR` 32) :: Word8
      b5 = fromIntegral (texId `shiftR` 40) :: Word8
      b6 = fromIntegral (texId `shiftR` 48) :: Word8
      b7 = fromIntegral (texId `shiftR` 56) :: Word8
  in UICmdRaw uiDrawImage 0 (x,y,w,h) (BS.pack [b0,b1,b2,b3,b4,b5,b6,b7])
-- Splitter widgets
cmdToRaw (HSplitter i val thick) = UICmdRaw uiHSplitter i (val,thick,0,0) BS.empty
cmdToRaw (VSplitter i val thick) = UICmdRaw uiVSplitter i (val,thick,0,0) BS.empty
cmdToRaw (SetCursorPos x y)      = UICmdRaw uiSetCursorPos 0 (x,y,0,0) BS.empty
cmdToRaw (PushFont size semibold) = UICmdRaw uiPushFont 0
  (size, if semibold then 1 else 0,0,0) BS.empty
cmdToRaw PopFont                 = UICmdRaw uiPopFont 0 (0,0,0,0) BS.empty
cmdToRaw (ColorButtonSized i t r g b w h) =
  UICmdRaw uiColorButtonSized i (w,h,fromIntegral (packRgb r g b),0) (truncText t)
cmdToRaw (ColorButtonSizedTxt i t r g b tr tg tb w h) =
  UICmdRaw uiColorButtonSized i (w,h,fromIntegral (packRgb r g b),fromIntegral (packRgb tr tg tb) + 1) (truncText t)
cmdToRaw (DrawRectFilledRounded x y w h r g b rounding) =
  UICmdRaw uiDrawRectFilledRounded 0 (x,y,w,h)
    (BS.pack [toByte r, toByte g, toByte b, toRadiusByte rounding])
cmdToRaw (Spacer h)              = UICmdRaw uiSpacer 0 (0,h,0,0) BS.empty
cmdToRaw (FloatWindow title) = UICmdRaw uiFloatWindow 0 (0,0,0,0) (truncText title)
cmdToRaw AnchorBottomFloor   = UICmdRaw uiAnchorBottomFloor 0 (0,0,0,0) BS.empty
cmdToRaw (DragArea i w h)    = UICmdRaw uiDragArea i (w,h,0,0) BS.empty
cmdToRaw (Picture slot w h)  = UICmdRaw uiPicture 0 (fromIntegral slot,w,h,0) BS.empty
cmdToRaw (PictureButton i slot w h picked) =
  UICmdRaw uiPictureButton i (fromIntegral slot,w,h,if picked then 1 else 0) BS.empty

-- | Marshal a frame's commands for the FFI: 'cmdToRaw' for everything, except that free
-- text ('UIText', 'UITextHang', 'ColorText', 'ColorTextAtomic') is LOSSLESS. Text up to
-- 'uiTextByteBudget' bytes is one command, exactly as 'cmdToRaw' makes it. Longer text is
-- a head command (same opcode, same floats) followed by UI_TEXT_CONT ('uiTextCont')
-- commands, each a whole-character slice ('utf8Slices'); the engine joins them and draws
-- ONE wrapped item. Text over 'uiTextGatherCap' is cut on a whole character and ends
-- in "...".
--
-- Cost: one UTF-8 encode per text command (as before), and the length test reads that
-- same encoding; only a command over 127 B allocates anything extra. Written as one
-- recursion (not @concatMap@ over singletons) so short commands cost exactly what
-- @map cmdToRaw@ did. Use this at every production submit site; 'cmdToRaw' stays for
-- single-command uses (widget-id reads, selftests).
cmdsToRaws :: [UICmd] -> [UICmdRaw]
cmdsToRaws []       = []
cmdsToRaws (c : cs) = case c of
  UIText t                -> textRaws uiText (0,0,0,0) t rest
  UITextHang t            -> textRaws uiText (1,0,0,0) t rest
  ColorText t r g b       -> textRaws uiColorText (r,g,b,0) t rest
  ColorTextAtomic t r g b -> textRaws uiColorText (r,g,b,1) t rest
  ColorTextAtomicExact t r g b -> textRaws uiColorText (r,g,b,2) t rest
  -- [SUITE] only the OpenSuite ops and the later ones carry long text (a greyed big button's words): head + CONT,
  -- gathered by the engine's Suite dispatch. Every older Kit op keeps cmdToRaw's 127-B cut, byte-identical.
  Kit op wid t a b c'
    | fromEnum op >= fromEnum KitSuiteBegin -> textRawsId 58 wid (fromIntegral (fromEnum op), a, b, c') t rest
  _                       -> cmdToRaw c : rest
  where
    rest = cmdsToRaws cs

-- | One text command, prepended to @rest@: whole when it fits, else head + CONT slices.
textRaws :: Word32 -> (Float, Float, Float, Float) -> Text -> [UICmdRaw] -> [UICmdRaw]
textRaws op = textRawsId op 0

-- | 'textRaws' for a command that carries a widget id on its head.
textRawsId :: Word32 -> Word32 -> (Float, Float, Float, Float) -> Text -> [UICmdRaw] -> [UICmdRaw]
textRawsId op wid fs t rest
  | BS.length bs <= uiTextByteBudget = UICmdRaw op wid fs bs : rest
  | otherwise = case utf8Slices capped of
      (h : conts) -> UICmdRaw op wid fs h
                       : foldr (\s acc -> UICmdRaw uiTextCont 0 (0,0,0,0) s : acc) rest conts
      []          -> UICmdRaw op wid fs BS.empty : rest
  where
    bs = TE.encodeUtf8 t
    capped
      | BS.length bs <= uiTextGatherCap = bs
      | otherwise = utf8Prefix (uiTextGatherCap - 3) bs <> BS8.pack "..."

packRgb :: Float -> Float -> Float -> Word32
packRgb r g b =
  (fromIntegral (toByte r) `shiftL` 16)
  .|. (fromIntegral (toByte g) `shiftL` 8)
  .|. fromIntegral (toByte b)

toRadiusByte :: Float -> Word8
toRadiusByte = fromIntegral . (round :: Float -> Int) . max 0 . min 255

-- | Convert raw C event to high-level event
rawToEvent :: UIEventRaw -> UIEvent
rawToEvent (UIEventRaw ty eid (f0, f1, f2, f3))
  | ty == evtButtonClicked   = ButtonClicked eid
  | ty == evtSliderChanged   = SliderChanged eid f0
  | ty == evtCheckboxToggled = CheckboxToggled eid (f0 > 0.5)
  | ty == evtTreeToggled     = TreeToggled eid (f0 > 0.5)
  | ty == evtTextChanged     = TextChanged eid
  | ty == evtComboSelected   = ComboSelected eid (round f0)
  | ty == evtMenuItemClicked = MenuItemClicked eid
  | ty == evtTabChanged      = TabChanged eid (round f0)
  | ty == evtMapDoubleClicked = MapDoubleClicked eid f0 f1
  | ty == evtMapScrolled      = MapScrolled eid f0
  | ty == evtSplitterDragged  = SplitterDragged eid f0
  | ty == evtTabClosed        = TabClosed eid
  | ty == evtButtonRightClicked = ButtonRightClicked eid f0 f1
  | ty == evtButtonDoubleClicked = ButtonDoubleClicked eid
  | ty == evtPanelDroppedOnCorner = PanelDroppedOnCorner eid (round f0)
  | ty == evtDragArea         = DragAreaMoved eid f0 f1 f2 (round f3)
  | otherwise                = ButtonClicked eid  -- fallback

-- | Storable instance for UICmdRaw (160 bytes)
-- Layout: uint32 type, uint32 id, float[4], char[128]
instance Storable UICmdRaw where
  sizeOf    _ = 152   -- uint32 + uint32 + float[4] + char[128] = 4+4+16+128
  alignment _ = 4
  peek ptr = do
    ty <- peekByteOff ptr 0  :: IO Word32
    eid <- peekByteOff ptr 4 :: IO Word32
    f0 <- peekByteOff ptr 8  :: IO Float
    f1 <- peekByteOff ptr 12 :: IO Float
    f2 <- peekByteOff ptr 16 :: IO Float
    f3 <- peekByteOff ptr 20 :: IO Float
    let textPtr = plusPtr ptr 24
    txt <- BS.packCStringLen (castPtr textPtr, 128)
    let trimmed = BS.takeWhile (/= 0) txt
    return $ UICmdRaw ty eid (f0, f1, f2, f3) trimmed
  poke ptr (UICmdRaw ty eid (f0, f1, f2, f3) txt) = do
    pokeByteOff ptr 0  ty
    pokeByteOff ptr 4  eid
    pokeByteOff ptr 8  f0
    pokeByteOff ptr 12 f1
    pokeByteOff ptr 16 f2
    pokeByteOff ptr 20 f3
    -- Zero the text field, then copy
    let textPtr = plusPtr ptr 24
    fillBytes textPtr 0 128
    BS.useAsCStringLen txt $ \(src, len) ->
      copyBytes (castPtr textPtr) src (min len 127)

-- | Storable instance for UIEventRaw (24 bytes)
-- Layout: uint32 type, uint32 id, float[4]
instance Storable UIEventRaw where
  sizeOf    _ = 24
  alignment _ = 4
  peek ptr = do
    ty <- peekByteOff ptr 0  :: IO Word32
    eid <- peekByteOff ptr 4 :: IO Word32
    f0 <- peekByteOff ptr 8  :: IO Float
    f1 <- peekByteOff ptr 12 :: IO Float
    f2 <- peekByteOff ptr 16 :: IO Float
    f3 <- peekByteOff ptr 20 :: IO Float
    return $ UIEventRaw ty eid (f0, f1, f2, f3)
  poke ptr (UIEventRaw ty eid (f0, f1, f2, f3)) = do
    pokeByteOff ptr 0  ty
    pokeByteOff ptr 4  eid
    pokeByteOff ptr 8  f0
    pokeByteOff ptr 12 f1
    pokeByteOff ptr 16 f2
    pokeByteOff ptr 20 f3
