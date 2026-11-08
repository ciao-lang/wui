:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title,  "Bundle Hooks for WUI").

foreign_dep(node) {
    cmd(node).
    comment("Node (http://nodejs.org)").
}.
foreign_dep(npm_packages) {
    build_system(npm).
    package(codemirror). % https://codemirror.net
    % package('@popperjs/core'). % https://popper.js.org; TODO: requires for bootstrap
    % package(jquery). % https://jquery.com; TODO: avoid this dep
    % package(bootstrap). % http://getbootstrap.com; TODO: avoid this dep
    % package(bootswatch). % http://bootswatch.com; TODO: avoid this dep
    % Some web fonts
    package('source-sans-pro'). % https://github.com/adobe-fonts/source-sans-pro
    package('source-code-pro'). % https://github.com/adobe-fonts/source-code-pro
}.

% ---------------------------------------------------------------------------
% Prepare site/ for distribution (or file serving)

:- use_module(ciaobld(site_aux)).

% (hook)
custom_run(dist, []) :- !,
    site_build.

site_build :-
    % TODO: explain: this is similar to linking an executable!
    %   (it puts all resources together)
    site_copy_files,
    site_link_npm_node_modules.

site_copy_files :-
    % TODO: use other paths?
    % TODO: remove 'httpserv.file_path'/2 entries
    site_glob_cp(wui, 'src', '*.js', '/js'),
    site_glob_cp(wui, 'html/js', '*.js', '/js'),
    site_glob_cp(wui, 'html/css', '*.css', '/css'),
    % (for codemirror)
    site_glob_cp(wui, 'html/mode/ciao', '*.js', '/mode/ciao'),
    site_glob_cp(wui, 'html/theme', '*.css', '/theme'),
    % TODO: share
    site_glob_cp(core, 'library/syntax_highlight/css', '*.css', '/css'),
    site_glob_cp(lpdoc, 'etc', '*.css', '/css'),
    % TODO: share
    site_glob_cp(core, 'library/actmod_http', '*.js', '/js').

