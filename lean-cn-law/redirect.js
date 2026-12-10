const target = document.querySelector('link[rel=canonical]').href;
window.location.replace(target + window.location.search + window.location.hash);
