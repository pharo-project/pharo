"
I am the user interface that runs tests and shows their results. I am also a frame for the other analyses of code: each one is a plugin, in its own package.

```smalltalk
DrTests open
```

## Interactions with other packages

*Depends on*: `Spec2-Core` for the user interface, `Commander2` for the menus, and `SUnit-Core`.

*Used by*: the plugins of the packages `DrTests-*`: `DrTests-TestsRunner`, `DrTests-TestCoverage`, `DrTests-TestsProfiling`, `DrTests-CommentsToTests` and `DrTests-RottenGreenTestsFinder`.

I am registered as the tool `testRunner` of the image.

## Extension points

Subclass `DrTestsPlugin` to add an analysis. The plugin says which packages and items can be selected, runs on the `DTPluginConfiguration` made from the selection, and answers a `DTPluginResult`, which gives the tree of results. `MiniDrTests`, the small version of the tool, only shows the plugins that answer true to `allowMiniDrTests`.
"
Class {
	#name : 'ManifestDrTests',
	#superclass : 'PackageManifest',
	#category : 'DrTests-Manifest',
	#package : 'DrTests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestDrTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'SUnit-UI')
]
