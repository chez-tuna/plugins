// The line follows its view's sideways scroll, which only the page knows,
// as it knows the view's own. It moves its content rather than scroll
// itself, since its content is narrower than the view's longest line.
function follow(view) {
  const content = view.parentElement?.querySelector(":scope > .header-line > .header-line-content");
  if (content) content.style.translate = view.scrollLeft === 0 ? "" : `${-view.scrollLeft}px 0`;
}

document.addEventListener("scroll", (event) => {
  const view = event.target;
  if (view instanceof Element && view.matches(".layout-view > .view")) follow(view);
}, { capture: true, passive: true });

// The morph takes away a style the server did not send; this listener,
// added after Datastar's, puts it back before the browser paints.
document.addEventListener("datastar-fetch", (event) => {
  if (event.detail.type !== "datastar-patch-elements") return;
  for (const view of document.querySelectorAll(".layout-view > .header-line ~ .view")) follow(view);
});
