function ShowAndHide(name) {
    var x = document.getElementById(name);
    var z = document.getElementById("newsplash");
    var show = x.style.display == 'none';
    x.style.display = show ? 'block' : 'none';
    // The long splash has room for the extra text; see .newsplash--long in index.html
    z.classList.toggle("newsplash--long", show);
}
