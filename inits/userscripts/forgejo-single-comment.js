// Make Ctrl+Enter (or Cmd+Enter) in an inline diff comment post it right
// away, like clicking "Add single comment".
//
// Forgejo's own shortcut submits the form without a button, which starts a
// draft review that nobody else sees until it is submitted.
//
// While a draft is open Forgejo doesn't offer that button, but it still accepts
// a single comment, publishing the whole draft with it. "Add review comment"
// still adds to the draft.
//
// Replies keep Forgejo's behavior, which posts them right away.

function submitAsSingle(draftButton) {
  const { name, value } = draftButton;
  draftButton.name = 'single_review';
  draftButton.value = 'true';
  // Forgejo reads the button's name and value before click() returns.
  draftButton.click();
  draftButton.name = name;
  draftButton.value = value;
}

document.addEventListener(
  'keydown',
  (e) => {
    const isSubmitKey = e.key === 'Enter' && (e.ctrlKey || e.metaKey);
    if (!isSubmitKey || e.isComposing) {
      return;
    }
    const form = e.target.closest('form');
    const singleButton = form?.querySelector('button[name="single_review"]');
    const draftButton = form?.querySelector('button[name="pending_review"]');
    if (!singleButton && !draftButton) {
      return;
    }
    e.preventDefault();
    e.stopImmediatePropagation();
    if (singleButton) {
      singleButton.click();
    } else {
      submitAsSingle(draftButton);
    }
  },
  // Capture, to run before Forgejo's handler.
  true
);
