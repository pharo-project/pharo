"
I hold messages of `String` that find a class from its name, such as `asClassIfAbsent:`, `asClassIfPresent:` and `asClassInEnvironment:`. They are handy in scripts.
They search the globals of the image, unless an environment is given. In the code of a tool, ask the environment you work on instead.
"
Class {
	#name : 'ManifestScriptingExtensions',
	#superclass : 'PackageManifest',
	#category : 'ScriptingExtensions-Manifest',
	#package : 'ScriptingExtensions',
	#tag : 'Manifest'
}
