/* Reposition the existing pickers; no second copy of the selection state. */
(function () {
    "use strict";
    function install() {
        const page = document.getElementById("traces-page");
        const panel = document.getElementById("parameter-controls");
        const nav = document.querySelector(".dashboard aside nav");
        if (!page || !panel || !nav) return;
        mount.disconnect();
        const sidebar = nav.parentElement;
        const fields = document.getElementById("fixed-panel");
        const desktop = window.matchMedia("(min-width: 981px)");

        function position() {
            if (page.getClientRects().length) {
                delete panel.dataset.quick;
                return;
            }
            if (!desktop.matches || fields.hidden) {
                panel.dataset.quick = "hidden";
                return;
            }
            const top = Math.ceil(nav.getBoundingClientRect().bottom) + 12;
            if (!panel.dataset.quick || panel.dataset.quick === "hidden") {
                panel.dataset.quick = "measuring";
            }
            panel.style.setProperty("--quick-top", `${top}px`);
            const width = sidebar.clientWidth;
            panel.style.setProperty("--quick-width", `${width}px`);
            const fits = top + panel.offsetHeight + 12 <= sidebar.clientHeight;
            panel.dataset.quick = fits ? "visible" : "measuring";
        }

        // Dock before paint on navigation. Resize writes must instead wait
        // for the next frame because docking changes the pickers' own size.
        const navigation = new MutationObserver(position);
        navigation.observe(page, {attributeFilter: ["style"]});
        navigation.observe(fields, {attributeFilter: ["hidden"]});
        let pending = 0;
        const sizes = new ResizeObserver(() => {
            cancelAnimationFrame(pending);
            pending = requestAnimationFrame(position);
        });
        [nav, sidebar, panel].forEach(el => sizes.observe(el));
        desktop.addEventListener("change", position);
        position();
    }
    const mount = new MutationObserver(install);
    mount.observe(document.documentElement, {childList: true, subtree: true});
    install();
}());
