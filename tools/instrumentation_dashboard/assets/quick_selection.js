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

        function inline() {
            delete panel.dataset.quick;
            delete nav.dataset.quickScroll;
            nav.style.removeProperty("max-height");
        }

        function position() {
            if (page.getClientRects().length || !desktop.matches) {
                inline();
                return;
            }
            if (!panel.dataset.quick) panel.dataset.quick = "measuring";
            panel.style.setProperty("--quick-width", `${sidebar.clientWidth}px`);
            const bottom = Math.min(
                window.innerHeight, sidebar.getBoundingClientRect().bottom,
            );
            const available = Math.floor(
                bottom - nav.getBoundingClientRect().top - panel.offsetHeight,
            ) - 24;
            // Leave room for several navigation rows or keep the pickers inline.
            if (available < 108) {
                inline();
                return;
            }
            nav.style.maxHeight = `${available}px`;
            nav.dataset.quickScroll = "";
            const top = Math.ceil(nav.getBoundingClientRect().bottom) + 12;
            panel.style.setProperty("--quick-top", `${top}px`);
            panel.dataset.quick = "visible";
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
