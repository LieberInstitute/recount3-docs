// recount3 study explorer: copy buttons and scrolling to the selected project

function showCopied(button) {
    var label = button.querySelector('.copy-label');
    if (!label) return;
    var original = label.textContent;
    label.textContent = 'Copied!';
    setTimeout(function () {
        label.textContent = original;
    }, 1500);
}

function copyText(text, button) {
    if (navigator.clipboard && window.isSecureContext) {
        navigator.clipboard.writeText(text).then(function () {
            showCopied(button);
        });
    } else {
        var area = document.createElement('textarea');
        area.value = text;
        document.body.appendChild(area);
        area.select();
        document.execCommand('copy');
        document.body.removeChild(area);
        showCopied(button);
    }
}

document.addEventListener('click', function (event) {
    var codeButton = event.target.closest('.copy-btn');
    if (codeButton) {
        var target = document.getElementById(codeButton.dataset.target);
        if (target) copyText(target.innerText, codeButton);
        return;
    }
    var linkButton = event.target.closest('.copy-link-btn');
    if (linkButton) {
        copyText(window.location.href, linkButton);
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
});
