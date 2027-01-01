"
I am the driver of `OSWindow-Core` that uses the SDL2 library, called through `UnifiedFFI`. Pharo opens its windows with me.

- `OSSDL2Driver` creates the windows, and reads the events of SDL2 in a loop.
- `SDL2` holds the functions of the library. The other classes with the prefix `SDL` are mostly its structures and constants.
- `SDLOSXPlatform` and the other platform classes hold what differs between the systems, such as the menu of the application on macOS.

An application uses `OSWindow`, not my classes.

## Interactions with other packages

*Depends on*:
- `OSWindow-Core`, whose driver, windows and events I implement.
- `UnifiedFFI`, for the calls to the library.
- `Athens-Cairo`, to draw with Athens in a window.

*Used by*: `OSWindow-Core`, which needs me to recover the windows of a saved image.
"
Class {
	#name : 'ManifestOSWindowSDL2',
	#superclass : 'PackageManifest',
	#category : 'OSWindow-SDL2-Manifest',
	#package : 'OSWindow-SDL2',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestOSWindowSDL2 class >> ruleUnaryAccessingMethodWithoutReturnRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#OSSDL2BackendWindow #hide #false)) #'2020-07-20T09:01:23.699228+02:00') )
]
