// Google Analytics for the recount3 study explorer: the recount3 Google tag
// (GTM-KKHG2J3Q), which sends the data to the recount3 GA4 property
// (G-1DXM4RQR03). gtag() is always defined, so app.js can call it, but the
// tag is only loaded on shinyapps.io, so local testing isn't counted.
window.dataLayer = window.dataLayer || [];
function gtag() {
    dataLayer.push(arguments);
}

function loadGoogleTag() {
    gtag('js', new Date());
    var script = document.createElement('script');
    script.async = true;
    script.src = 'https://www.googletagmanager.com/gtm.js?id=GTM-KKHG2J3Q';
    document.head.appendChild(script);
}

if (/(^|\.)shinyapps\.io$/.test(window.location.hostname)) {
    loadGoogleTag();
}
