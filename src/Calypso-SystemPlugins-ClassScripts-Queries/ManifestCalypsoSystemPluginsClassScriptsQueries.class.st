"
I find the class methods that can be run from a browser: `initialize`, and the methods with the pragmas `<script>`, `<script:>`, `<example>` or `<sampleInstance>`.
`Calypso-SystemPlugins-ClassScripts-Browser` shows them.

## Extension points

`ClyClassScript` is subclassed to define another kind of script: which methods it takes and how to run them.
"
Class {
	#name : 'ManifestCalypsoSystemPluginsClassScriptsQueries',
	#superclass : 'PackageManifest',
	#category : 'Calypso-SystemPlugins-ClassScripts-Queries-Manifest',
	#package : 'Calypso-SystemPlugins-ClassScripts-Queries',
	#tag : 'Manifest'
}
