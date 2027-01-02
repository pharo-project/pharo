"
I show in the code editor the nodes that deserve attention, with a colour and an icon in the margin: breakpoints, `halt`, `flag:`, links of `Reflectivity`, errors and warnings.

## Interactions with other packages

*Depends on*: `AST-Core` for the visitor, and `Reflectivity` for the links.

*Used by*: `Calypso-SystemTools-Core`, `Spec2-Code`, `NewTools-MethodBrowsers`, and `Calypso-SystemPlugins-DebugPoints-Browser`.

## Extension points

- A subclass of `IconStyler` marks another kind of node. It is used by the tools when its class side answers `true` to `isStaticStyler`. `PharoDocComment` adds one for the examples in comments.
- A subclass of `IconStylerRenderer` draws the marks in another kind of editor. I only have the one for Rubric.
"
Class {
	#name : 'ManifestReflectivityTools',
	#superclass : 'PackageManifest',
	#category : 'Reflectivity-Tools-Manifest',
	#package : 'Reflectivity-Tools',
	#tag : 'Manifest'
}
