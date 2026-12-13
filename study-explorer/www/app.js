// recount3 study explorer: copy buttons, scrolling to the selected project,
// and Google Analytics events (gtag() is defined in google-analytics.js)

function track(name, params) {
    if (typeof gtag === 'function') gtag('event', name, params || {});
}

function showCopied(button) {
    var label = button.querySelector('.copy-label');
    if (!label) return;
    var original = label.textContent;
    label.textContent = 'Copied!';
    setTimeout(function () {
        label.textContent = original;
    }, 1500);
}

function copyWithTextarea(text, button) {
    var area = document.createElement('textarea');
    area.value = text;
    document.body.appendChild(area);
    area.select();
    document.execCommand('copy');
    document.body.removeChild(area);
    showCopied(button);
}

function copyText(text, button) {
    if (navigator.clipboard && window.isSecureContext) {
        navigator.clipboard.writeText(text).then(
            function () {
                showCopied(button);
            },
            function () {
                copyWithTextarea(text, button);
            }
        );
    } else {
        copyWithTextarea(text, button);
    }
}

document.addEventListener('click', function (event) {
    var codeButton = event.target.closest('.copy-btn');
    if (codeButton) {
        var target = document.getElementById(codeButton.dataset.target);
        if (target) copyText(target.innerText, codeButton);
        track('copy_code', { code: codeButton.dataset.target });
        return;
    }
    var linkButton = event.target.closest('.copy-link-btn');
    if (linkButton) {
        copyText(window.location.href, linkButton);
        track('copy_project_link');
        return;
    }
    var download = event.target.closest('#downloadData, #downloadBigWigList');
    if (download) {
        track('download_list', {
            list: download.id === 'downloadData' ? 'projects' : 'bigwig_files'
        });
    }
});

// Which tabs people use
$(document).on('shiny:inputchanged', function (event) {
    if (event.name === 'nav' || event.name === 'access_tabs') {
        track('view_tab', { tab_group: event.name, tab: event.value });
    }
});

$(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('scroll_to', function (id) {
        // Wait for the project details to be shown
        setTimeout(function () {
            var element = document.getElementById(id);
            if (element) element.scrollIntoView({ behavior: 'smooth', block: 'start' });
        }, 300);
    });
    Shiny.addCustomMessageHandler('track', function (message) {
        track(message.name, message.params);
    });
});
