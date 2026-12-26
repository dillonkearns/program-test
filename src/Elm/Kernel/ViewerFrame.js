/*

import Elm.Kernel.Scheduler exposing (binding, succeed, fail)
import Elm.Kernel.Utils exposing (Tuple0)

*/


// Changing the src of an iframe adds to the browser history of the whole page, so the back button would go back one step in
// one iframe at a time. This changes what's after the # in its URL without that.
var _ViewerFrame_setFragment = F2(function(id, step)
{
    return __Scheduler_binding(function(callback)
    {
        var frame = document.getElementById(id);
        var location = frame && frame.contentWindow && frame.contentWindow.location;

        // While it's still loading it's at about:blank, and changing the URL would stop it from loading
        if (location && location.href.indexOf('about:') !== 0)
        {
            _ViewerFrame_untype(frame, step);
            location.replace(location.href.split('#')[0] + '#' + step);
        }

        callback(__Scheduler_succeed(__Utils_Tuple0));
    });
});


// Stop typing. If we go back to before the text was typed, take it out of the field. Most of the time the app does that by itself,
// but not if it doesn't control what's in the field.
function _ViewerFrame_untype(frame, step)
{
    clearInterval(frame.e2eTyping);
    frame.e2eTyped = (frame.e2eTyped || []).filter(function(typed)
    {
        if (typed.step < step) { return true; }
        typed.field.value = typed.before;
        return false;
    });
}


function _ViewerFrame_find(doc, kind, value)
{
    if (kind === 'link')
    {
        return Array.from(doc.querySelectorAll('a[href]')).find(function(link)
        {
            return link.getAttribute('href') === value || link.href === value;
        });
    }

    var element = doc.getElementById(value);
    return kind === 'form' && element
        ? element.querySelector('[type="submit"], button:not([type])') || element
        : element;
}


// Like scrollIntoView, but that also scrolls the page that the iframe is in.
function _ViewerFrame_reveal(element)
{
    var doc = element.ownerDocument;
    var win = doc.defaultView;

    for (var parent = element.parentElement; parent && parent !== doc.body && parent !== doc.documentElement; parent = parent.parentElement)
    {
        var overflow = win.getComputedStyle(parent).overflowY;
        if ((overflow === 'auto' || overflow === 'scroll') && parent.scrollHeight > parent.clientHeight)
        {
            var inner = element.getBoundingClientRect();
            var outer = parent.getBoundingClientRect();
            if (inner.top < outer.top || inner.bottom > outer.bottom)
            {
                parent.scrollBy({ top: inner.top - outer.top - Math.max(0, (outer.height - inner.height) / 2), behavior: 'instant' });
            }
        }
    }

    var rect = element.getBoundingClientRect();
    if (rect.top < 0 || rect.bottom > win.innerHeight)
    {
        win.scrollBy({ top: rect.top - Math.max(0, (win.innerHeight - rect.height) / 2), behavior: 'instant' });
    }
}


// Where something is on a client's screen, once the iframe shows this step and the element has stopped moving.
// The title of the page in the iframe ends with the step that it shows.
var _ViewerFrame_locate = F5(function(id, step, kind, value, toRect)
{
    return __Scheduler_binding(function(callback)
    {
        var startedAt = Date.now();
        var foundAt = 0;
        var last = '';
        var timer = setInterval(look, 40);

        function done(result)
        {
            clearInterval(timer);
            callback(result);
        }

        function look()
        {
            var frame = document.getElementById(id);
            var doc = frame && frame.contentDocument;
            var now = Date.now();

            if (!frame || now - startedAt > 4000) { return done(__Scheduler_fail(__Utils_Tuple0)); }
            if (!doc || !doc.title.endsWith(' #' + step)) { return; }

            var element = _ViewerFrame_find(doc, kind, value);
            if (!element) { return done(__Scheduler_fail(__Utils_Tuple0)); }

            if (!foundAt)
            {
                foundAt = now;
                if (kind !== 'still') { _ViewerFrame_reveal(element); }
            }

            var rect = element.getBoundingClientRect();
            var place = [rect.left, rect.top, rect.width, rect.height].map(Math.round).join();
            if (place === last || now - foundAt > 500)
            {
                return done(__Scheduler_succeed(A4(toRect, rect.left, rect.top, rect.width, rect.height)));
            }
            last = place;
        }

        return function() { clearInterval(timer); };
    });
});


// Put text in a field letter by letter, in at most this many milliseconds.
var _ViewerFrame_typeText = F5(function(id, step, fieldId, text, duration)
{
    return __Scheduler_binding(function(callback)
    {
        var frame = document.getElementById(id);
        var field = frame && frame.contentDocument && frame.contentDocument.getElementById(fieldId);
        var isText = field && (field.tagName === 'TEXTAREA'
            || field.tagName === 'INPUT' && /^(text|search|email|url|tel|password)$/.test(field.type));

        function done() { callback(__Scheduler_succeed(__Utils_Tuple0)); }

        if (!isText) { return done(); }

        clearInterval(frame.e2eTyping);
        frame.e2eTyped = (frame.e2eTyped || []).concat({ field: field, before: field.value, step: step });

        var letters = Array.from(text);
        var kept = text.startsWith(field.value) ? Array.from(field.value).length : 0;
        var startedAt = Date.now();
        var isStill = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
        var timer = setInterval(function()
        {
            var part = isStill ? 1 : Math.min(1, (Date.now() - startedAt) / Math.max(1, duration));
            field.value = letters.slice(0, kept + Math.ceil((letters.length - kept) * part)).join('');
            field.scrollLeft = field.scrollWidth;
            if (part === 1)
            {
                clearInterval(timer);
                done();
            }
        }, 30);
        frame.e2eTyping = timer;

        return function() { clearInterval(timer); };
    });
});


// Wait until what's in the model now is on the screen. In a tab that you can't see, that's once you look at it again.
var _ViewerFrame_drawn = __Scheduler_binding(function(callback)
{
    var id = requestAnimationFrame(function()
    {
        id = requestAnimationFrame(function() { callback(__Scheduler_succeed(__Utils_Tuple0)); });
    });

    return function() { cancelAnimationFrame(id); };
});
