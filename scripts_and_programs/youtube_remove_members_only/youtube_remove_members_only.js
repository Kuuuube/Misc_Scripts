// ==UserScript==
// @name         Youtube Remove Members Only
// @namespace    https://github.com/Kuuuube/Misc_Scripts/tree/main/scripts_and_programs/youtube_remove_members_only
// @version      0.3
// @description  Removes members only videos from channel video lists.
// @author       Kuuube
// @match        *://www.youtube.com/*
// @icon         https://www.google.com/s2/favicons?sz=64&domain=youtube.com
// ==/UserScript==

function remove_members_only() {
    let video_containers = document.querySelectorAll("ytd-rich-item-renderer.ytd-rich-grid-renderer")
    for (let i = video_containers.length - 1; i >= 0; i--) {
        // video length badges (present on all videos) also have `.ytBadgeShapeText`
        for (const badge_shape_text of video_containers[i].querySelectorAll(".ytBadgeShapeText")) {
            if (badge_shape_text.textContent.match(/(Members first|Members only)/g)) {
                video_containers[i].remove();
            }
        }
    }

    let homepage_sections = document.querySelectorAll("ytd-rich-section-renderer");
    for (const section of homepage_sections) {
        if (section.textContent.match(/Get more from memberships/g)) {
            section.remove();
        }
    }
}

(function() {
    remove_members_only();
    const observer = new MutationObserver(function() {remove_members_only()});
    observer.observe((document.documentElement), {childList: true, subtree: true});
})();