"
I load the Morphic desktop on top of `BaselineOfMorphicWidgets`: halos, the taskbar, mission control, notifications, the world menu, file drops and the settings, and `Morphic-Initialization`, which starts the desktop UI.

`BaselineOfMorphic` loads me with the widgets.
"
Class {
	#name : 'BaselineOfMorphicDesktop',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfMorphicDesktop',
	#package : 'BaselineOfMorphicDesktop'
}

{ #category : 'baselines' }
BaselineOfMorphicDesktop >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'MorphicWidgets'.
		spec baseline: 'NewValueHolder' with: [ spec loads: 'Core' ].

		spec baseline: 'Settings'.
		spec baseline: 'UIManager'.
		spec baseline: 'FreeType' with: [ spec loads: 'Core' ].
		spec package: 'StartupPreferences' with: [ spec requires: #( 'Settings' ) ]. "This should move out of Morphic"
		spec baseline: 'UnifiedFFI' with: [ spec loads: 'minimal' ].
		spec package: 'Native-Browser' with: [ spec requires: 'UnifiedFFI' ].
		spec package: 'WebBrowser-Core' with: [ spec requires: 'UnifiedFFI' ].
		"File drops on the desktop"
		spec package: 'System-FileRegistry'.

		spec package: 'Growl' with: [ spec requires: #( 'MorphicWidgets' ) ].
		spec package: 'Morphic-Widgets-Taskbar' with: [ spec requires: #( 'MorphicWidgets' ) ].
		spec package: 'Morphic-Widgets-MissionControl' with: [ spec requires: #( 'MorphicWidgets' ) ].
		"Halos plug into the world's root event handler, and open menus"
		spec package: 'Morphic-Halos' with: [ spec requires: #( 'MorphicWidgets' ) ].
		"The world menu, the windows menu, the selection rectangle and the quit dialog"
		spec
			package: 'Morphic-Desktop'
			with: [ spec requires: #( 'Morphic-Halos' 'Morphic-Widgets-Taskbar' 'Growl' 'System-FileRegistry' ) ].

		spec package: 'Settings-Graphics' with: [ spec requires: #( 'MorphicWidgets' ) ].
		spec package: 'Settings-Polymorph' with: [ spec requires: #( 'Morphic-Halos' ) ].
		spec package: 'Settings-System'.
		"the following package is listed here to be after Setting core 
		however conceptually it could be placed somewhere else."
		spec package: 'Formatter-Settings'.

		"Sets up Morphic and starts its UI; the bootstrap runs it after loading Pharo"
		spec
			package: 'Morphic-Initialization'
			with: [ spec requires: #( 'MorphicWidgets' 'UIManager' 'FreeType' 'Morphic-Widgets-Taskbar' 'Settings-Graphics' 'Settings-Polymorph' 'Morphic-Halos' 'Morphic-Desktop' ) ].

		spec package: 'Morphic-Widgets-Taskbar-Tests' with: [ spec requires: #( 'Morphic-Widgets-Taskbar' ) ].
		spec package: 'Morphic-Desktop-Tests' with: [ spec requires: #( 'Morphic-Desktop' 'Morphic-Initialization' ) ].
		spec package: 'Morphic-Widgets-MissionControl-Tests' with: [ spec requires: #( 'Morphic-Widgets-MissionControl' ) ].

		spec group: 'Tests' with: #( 'Morphic-Widgets-Taskbar-Tests' 'Morphic-Desktop-Tests' 'Morphic-Widgets-MissionControl-Tests' ) ]
]
