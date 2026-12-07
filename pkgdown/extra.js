// Gallery sliders: arrow buttons scroll the track by about one slide and
// hide at either end of it
document.addEventListener("DOMContentLoaded", () => {
  document.querySelectorAll(".gallery-slider").forEach((slider) => {
    const track = slider.querySelector(".gallery-track");
    const prev = slider.querySelector(".gallery-prev");
    const next = slider.querySelector(".gallery-next");
    const step = () => track.clientWidth * 0.8;

    // 1px slack absorbs subpixel scroll positions
    const update = () => {
      const end = track.scrollWidth - track.clientWidth;
      prev.hidden = track.scrollLeft <= 1;
      next.hidden = track.scrollLeft >= end - 1;
    };

    prev.addEventListener("click", () => {
      track.scrollBy({ left: -step(), behavior: "smooth" });
    });
    next.addEventListener("click", () => {
      track.scrollBy({ left: step(), behavior: "smooth" });
    });

    track.addEventListener("scroll", update, { passive: true });
    // Lazy images widen the track as they load; load events don't bubble
    track.addEventListener("load", update, true);
    window.addEventListener("resize", update);
    update();
  });
});
