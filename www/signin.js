// Sign-in panel: location + kiosk input behaviour.

// ---- Geolocation -------------------------------------------------------------
// Sends input$geo to Shiny: {ok: true, lat, lon, accuracy} or
// {ok: false, code, message}. Re-checks every minute so the panel disappears if
// the device leaves. A brief GPS hiccup (timeout / unavailable) is ignored as
// long as there was a good reading in the last 5 minutes.
//
// Browsers only allow location on HTTPS (or localhost). If the app is embedded
// in an <iframe>, the iframe needs allow="geolocation" or this is blocked.
(function () {
    var REFRESH_MS = 60 * 1000;
    var GRACE_MS = 5 * 60 * 1000;
    var lastGood = 0;

    function send(payload) {
        if (window.Shiny && Shiny.setInputValue) {
            Shiny.setInputValue('geo', payload, { priority: 'event' });
        }
    }

    function locate() {
        if (!navigator.geolocation) {
            send({ ok: false, code: 0, message: 'Geolocation is not supported by this browser.' });
            return;
        }
        navigator.geolocation.getCurrentPosition(
            function (pos) {
                lastGood = Date.now();
                send({
                    ok: true,
                    lat: pos.coords.latitude,
                    lon: pos.coords.longitude,
                    accuracy: pos.coords.accuracy
                });
            },
            function (err) {
                var transient = err.code !== 1;   // 1 = permission denied
                if (transient && Date.now() - lastGood < GRACE_MS) return;
                send({ ok: false, code: err.code, message: err.message });
            },
            { enableHighAccuracy: true, timeout: 15000, maximumAge: 30000 }
        );
    }

    $(document).on('shiny:connected', function () {
        locate();
        setInterval(locate, REFRESH_MS);
    });
})();


// ---- Kiosk input -------------------------------------------------------------
// The ID box is a plain input (not a Shiny input), so there is no debounce:
// Enter or the button sends the exact text straight to the server.
function submitSigninId() {
    var box = document.getElementById('signin_id');
    if (!box || !window.Shiny) return;
    Shiny.setInputValue(
        'signin_submit',
        { id: box.value, n: Date.now() },
        { priority: 'event' }
    );
}

$(document).on('keydown', '#signin_id', function (e) {
    if (e.key !== 'Enter') return;
    e.preventDefault();
    submitSigninId();
});

$(document).on('click', '#signin_go', submitSigninId);

// Delete buttons in the recent list.
$(document).on('click', '.recent-del', function () {
    var d = this.dataset;
    Shiny.setInputValue(
        'signin_delete_req',
        { row: d.row, student: d.student, time: d.time, date: d.date },
        { priority: 'event' }
    );
});

$(document).on('shiny:connected', function () {
    // Shiny requires custom-message handlers to take exactly ONE argument;
    // a zero-argument function throws and stops the app from starting.
    Shiny.addCustomMessageHandler('signin_clear', function (msg) {
        var box = document.getElementById('signin_id');
        if (!box) return;
        box.value = '';
        box.focus();
    });

    Shiny.addCustomMessageHandler('signin_focus', function (opts) {
        var box = document.getElementById('signin_id');
        if (!box) return;
        box.focus();
        if (opts && opts.select) box.select();
    });
});