// IntersectionObserver over every element matching a selector: `enter` is
// called with an element's id when it comes near the viewport, `leave` when
// it goes well out of it. Returns the function that stops observing.
export const observeImpl = (selector) => (enter) => (leave) => () => {
  const observer = new IntersectionObserver((entries) => {
    for (const entry of entries) {
      if (entry.isIntersecting) enter(entry.target.id)();
      else leave(entry.target.id)();
    }
  }, { rootMargin: "400px 0px" });
  document.querySelectorAll(selector).forEach((element) => observer.observe(element));
  return () => observer.disconnect();
};
