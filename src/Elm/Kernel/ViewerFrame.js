/*

import Elm.Kernel.Scheduler exposing (binding, succeed)
import Elm.Kernel.Utils exposing (Tuple0)

*/


// Changing the src of an iframe adds to the browser history of the whole page, so the back button would go back one step in
// one iframe at a time. This changes what's after the # in its URL without that.
var _ViewerFrame_setFragment = F2(function(id, fragment)
{
    return __Scheduler_binding(function(callback)
    {
        var frame = document.getElementById(id);
        var location = frame && frame.contentWindow && frame.contentWindow.location;

        // While it's still loading it's at about:blank, and changing the URL would stop it from loading
        if (location && location.href.indexOf('about:') !== 0)
        {
            location.replace(location.href.split('#')[0] + '#' + fragment);
        }

        callback(__Scheduler_succeed(__Utils_Tuple0));
    });
});
