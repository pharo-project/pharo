"
I hold the taskbar at the bottom of the world, with a button for each window, and the list of windows that opens with Alt and Tab.

- `TaskbarMorph` is the taskbar, and `TaskListMorph` the list.
- `TaskbarRootEventHandler` adds the keys of the taskbar to a world.

*Used by*: `Morphic-Desktop`, which adds me to the desktop, and `Spec2-Adapters-Morphic`.

*Extension point*: a morph uses the trait `TShowInTaskbar` to have a button in the taskbar without being a window.
"
Class {
	#name : 'ManifestMorphicWidgetsTaskbar',
	#superclass : 'PackageManifest',
	#category : 'Morphic-Widgets-Taskbar-Manifest',
	#package : 'Morphic-Widgets-Taskbar',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMorphicWidgetsTaskbar class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Localization')
]
