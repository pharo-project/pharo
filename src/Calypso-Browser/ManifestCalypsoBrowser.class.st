"
I hold the widgets and the behavior that all the browsers of Calypso share: the panes that list the results of a query, the tabs with the tools, the toolbar, the status bar and the navigation history.
I do not define a complete browser. `Calypso-SystemTools-FullBrowser` and `Calypso-SystemTools-QueryBrowser` do.

## Entry points

- `ClyBrowserMorph` is the superclass of the browsers.
- `ClyQueryViewMorph` is a pane. It shows the result of a query in a table.
- `ClyBrowserToolMorph` is the superclass of the tools opened in the tabs.
- `ClyBrowserContext` describes what is selected in a browser.

## Interactions with other packages

*Depends on*:
- `Calypso-NavigationModel`, for the queries and their results.
- `Calypso-Commands`, for the commands of the menus and the toolbar.
- `Morphic-Core`, `Morphic-Widgets` and `Morphic-Widgets-FastTable`, for the widgets.

*Used by*: `Calypso-SystemTools-Core`, the browsers and the plugins that add something to see.

## Extension points

- `ClyBrowserToolMorph` is subclassed to add a tab.
- `ClyTableDecorator` is subclassed to change how the rows of the panes look, such as their icon or their color.
- `ClyBrowserPlugin` is subclassed to decorate the tools, and to limit some decorators to the browsers where the plugin is installed.

The tabs and the table decorators are declared in a `ClyCommandMap`, like the commands.
"
Class {
	#name : 'ManifestCalypsoBrowser',
	#superclass : 'PackageManifest',
	#category : 'Calypso-Browser-Manifest',
	#package : 'Calypso-Browser',
	#tag : 'Manifest'
}
