// Make Ctrl+Enter (or Cmd+Enter) in an inline diff comment post it right
// away, like clicking "Add single comment".
//
// Forgejo's own shortcut submits the form without a button, which starts a
// draft review that nobody else sees until it is submitted.
//
// Forms without that button (replies, or while a draft review is open) keep
// Forgejo's behavior.

document.addEventListener(
  'keydown',
  (e) => {
    const isSubmitKey = e.key === 'Enter' && (e.ctrlKey || e.metaKey);
    if (!isSubmitKey || e.isComposing) {
      return;
    }
    const form = e.target.closest('form');
    const button = form?.querySelector('button[name="single_review"]');
    if (!button) {
      return;
    }
    e.preventDefault();
    e.stopImmediatePropagation();
    button.click();
  },
  // Capture, to run before Forgejo's handler.
  true
);
