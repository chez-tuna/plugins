# web

Connects browser tabs to Tuna over HTTP: serves the page and Tuna's page module, runs each tab's input in the order the tab sent it, hands each upload to its handler on a server thread, and streams each tab's screen as Datastar morphs. A client's page can also be Scheme code, which receives the same screens, calls and questions as procedure calls. Its pages need Chrome 123, Firefox 121 or Safari 17.5, or later.

`src/web/page/datastar-rocket.js` is Datastar's `bundles/datastar-rocket.js`, Datastar with Rocket, copied unmodified from https://github.com/starfederation/datastar at tag `v1.0.5`, commit `fb03989a5fbb5584d15198e1a4bac151a848ef08`.
