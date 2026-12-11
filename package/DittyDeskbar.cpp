// Ditty in Deskbar's tray: its icon, for as long as it runs. Deskbar loads
// this add-on into its own process and keeps the view as an archive, made
// again by Instantiate, as Cally's item is
// (packages/cally/CallyDeskbar.cpp). A click opens its
// small player there, a double click hides Ditty or shows it again; a secondary click opens
// a menu.

#include <Bitmap.h>
#include <IconUtils.h>
#include <MenuItem.h>
#include <MessageRunner.h>
#include <Messenger.h>
#include <Node.h>
#include <PopUpMenu.h>
#include <Roster.h>
#include <View.h>
#include <Window.h>

#include <memory>

namespace {

const char* kSignature = "application/x-vnd.sente-ditty";
const char* kProgram = "/boot/system/apps/Ditty";
// The item's class, which build.sh names for the package's version, as
// Deskbar makes an item from the first add-on it loaded that has its class.
#define STRING_OF(name) #name
#define NAME_OF(name) STRING_OF(name)
const char* kClass = NAME_OF(ITEM_CLASS);
// The view's name, by which Ditty finds and removes the item.
const char* kName = "Ditty";
const uint32 kShow = 'mush';
const uint32 kHide = 'muhi';
const uint32 kOpen = 'muop';
// guitype's message of a Deskbar item clicked, with its "frame".
const uint32 kTray = 'gtry';
// How long one click waits to be the first of two.
const bigtime_t kSecondClick = 250000;
// Ditty's windows, by their titles, the first its main one.
const char* kWindows[] = {kName, "Equalizer", "Playlist"};
// How long Deskbar waits for Ditty to say whether it is hidden.
const bigtime_t kPatience = 250000;

}  // namespace

class _EXPORT ITEM_CLASS : public BView {
 public:
  explicit ITEM_CLASS(BRect frame) : BView(frame, kName, B_FOLLOW_NONE, B_WILL_DRAW) {
    LoadIcon();
  }

  explicit ITEM_CLASS(BMessage* archive) : BView(archive) { LoadIcon(); }

  // Out of the class, so it is in the add-on for BShelf to find by name.
  static BArchivable* Instantiate(BMessage* archive);

  status_t Archive(BMessage* archive, bool deep = true) const override {
    status_t status = BView::Archive(archive, deep);
    if (status == B_OK) status = archive->AddString("class", kClass);
    return status;
  }

  void AttachedToWindow() override {
    BView::AttachedToWindow();
    AdoptParentColors();
    SetDrawingMode(B_OP_ALPHA);
    SetBlendingMode(B_PIXEL_ALPHA, B_ALPHA_OVERLAY);
  }

  void DetachedFromWindow() override {
    waiting_.reset();
    BView::DetachedFromWindow();
  }

  void MessageReceived(BMessage* message) override {
    if (message->what != kOpen) {
      BView::MessageReceived(message);
    } else if (waiting_) {
      waiting_.reset();
      ClickDitty();
    }
  }

  void Draw(BRect) override {
    if (icon_) DrawBitmap(icon_.get(), icon_->Bounds(), Bounds(), B_FILTER_BITMAP_BILINEAR);
  }

  void MouseDown(BPoint where) override {
    BMessage* event = Window()->CurrentMessage();
    uint32 buttons = event->GetInt32("buttons", B_PRIMARY_MOUSE_BUTTON);
    int32 modifiers = event->GetInt32("modifiers", 0);
    if ((buttons & B_SECONDARY_MOUSE_BUTTON) == 0 && (modifiers & B_CONTROL_KEY) == 0) {
      int32 clicks = event->GetInt32("clicks", 1);
      if (clicks == 1) {
        BMessage open(kOpen);
        waiting_.reset(new BMessageRunner(BMessenger(this), &open, kSecondClick, 1));
      } else if (clicks == 2) {
        // Slower than that, its first click has opened the small player.
        if (waiting_)
          waiting_.reset();
        else
          ClickDitty();
        if (IsShown())
          HideDitty();
        else
          ShowDitty();
      }
      return;
    }
    BPopUpMenu menu(kName, false, false);
    menu.AddItem(IsShown() ? new BMenuItem("Hide Ditty", new BMessage(kHide))
                           : new BMenuItem("Show Ditty", new BMessage(kShow)));
    menu.AddItem(new BMenuItem("About Ditty", new BMessage(B_ABOUT_REQUESTED)));
    menu.AddSeparatorItem();
    menu.AddItem(new BMenuItem("Quit", new BMessage(B_QUIT_REQUESTED)));
    BMenuItem* chosen = menu.Go(ConvertToScreen(where), false, true);
    if (chosen == nullptr) return;
    if (chosen->Message()->what == kShow)
      ShowDitty();
    else if (chosen->Message()->what == kHide)
      HideDitty();
    else
      BMessenger(kSignature).SendMessage(chosen->Message()->what);
  }

 private:
  // Twice the points across, its pixels at air/OS's 200% scale.
  void LoadIcon() {
    BRect size(0, 0, Bounds().IntegerWidth() * 2 + 1, Bounds().IntegerHeight() * 2 + 1);
    icon_.reset(new BBitmap(size, B_RGBA32));
    BNode program(kProgram);
    if (BIconUtils::GetVectorIcon(&program, "BEOS:ICON", icon_.get()) != B_OK) icon_.reset();
  }

  static bool IsShown() {
    BMessage ask(B_GET_PROPERTY), reply;
    ask.AddSpecifier("Minimize");
    ask.AddSpecifier("Window", kWindows[0]);
    bool minimized = true;
    return BMessenger(kSignature).SendMessage(&ask, &reply, kPatience, kPatience) == B_OK &&
           reply.FindBool("result", &minimized) == B_OK && !minimized;
  }

  // Opens its small player, or closes it.
  void ClickDitty() {
    BMessage clicked(kTray);
    clicked.AddRect("frame", ConvertToScreen(Bounds()));
    BMessenger(kSignature).SendMessage(&clicked);
  }

  // A start of Ditty, which Haiku hands to the one running as a request to
  // come to the front.
  static void ShowDitty() { be_roster->Launch(kSignature); }

  static void HideDitty() {
    BMessenger ditty(kSignature);
    for (const char* window : kWindows) {
      BMessage hide(B_SET_PROPERTY);
      hide.AddSpecifier("Minimize");
      hide.AddSpecifier("Window", window);
      hide.AddBool("data", true);
      ditty.SendMessage(&hide);
    }
  }

  std::unique_ptr<BMessageRunner> waiting_;

  std::unique_ptr<BBitmap> icon_;
};

BArchivable* ITEM_CLASS::Instantiate(BMessage* archive) {
  if (!validate_instantiation(archive, kClass)) return nullptr;
  return new ITEM_CLASS(archive);
}

extern "C" _EXPORT BView* instantiate_deskbar_item(float maxWidth, float maxHeight) {
  (void)maxWidth;
  return new ITEM_CLASS(BRect(0, 0, maxHeight - 1, maxHeight - 1));
}
