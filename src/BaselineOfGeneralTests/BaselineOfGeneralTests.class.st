Class {
	#name : 'BaselineOfGeneralTests',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfGeneralTests',
	#package : 'BaselineOfGeneralTests'
}

{ #category : 'baselines' }
BaselineOfGeneralTests >> baseline: spec [
	"Needs to be re-sorted"

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Debugging' with: [ spec loads: #Tests ];
			baseline: 'SessionManagerTests' with: [
				spec
					className: 'BaselineOfSystemSessionManager';
					loads: #( 'Tests' ) ];
			baseline: 'System-CommandLineHandler-Tests' with: [
				spec
					className: 'BaselineOfSystemCommandLineHandler';
					loads: #( 'Tests' ) ];
			baseline: 'System-Support-Tests' with: [
				spec
					className: 'BaselineOfSystemSupport';
					loads: #( 'Tests' ) ];
			baseline: 'MorphicCore' with: [ spec loads: #Tests ];
			baseline: 'Display' with: [ spec loads: #Tests ];
			baseline: 'ZincHTTPGraphics' with: [ spec loads: #Tests ];
			package: 'NumberParser-Tests';
			package: 'Fuel-Core-Tests';
			package: 'Collections-Arithmetic-Tests';
			package: 'Metacello-CommandLine-Tests';
			baseline: 'Epicea' with: [ spec loads: #Tests ];
			package: 'Hiedra-Examples-Spec-Tests';
			baseline: 'Fonts' with: [ spec loads: #Tests ];
			baseline: 'FreeType' with: [ spec loads: #Tests ];
			baseline: 'Keymapping' with: [ spec loads: #Tests ];
			baseline: 'Scopes' with: [ spec loads: #Tests ];
			"The image file format tests draw with FormCanvas and read the logo from the settings"
			package: 'Graphics-Files-Tests';
			"Keymapping driven by morphs: Morph's keymapping methods live in Morphic-Widgets"
			package: 'Keymapping-Morphic-Tests' with: [ spec requires: #( 'Keymapping' ) ];
			package: 'Text-Tests';
			baseline: 'MorphicWidgets' with: [ spec loads: 'Morphic-Testing-Support' ];
			package: 'Morphic-Tests';
			package: 'Morphic-Widgets-FastTable-Tests';
				package: 'Morphic-Widgets-ColorPicker-Tests';
			package: 'PragmaCollector-Tests';
			package: 'Rubric-SpecFindReplaceDialog-Tests';
			package: 'Rubric-Tests';
			package: 'ScriptingExtensions-Tests';
			package: 'StartupPreferences-Tests';
			package: 'System-Utilities-Tests';
			package: 'System-Hashing-Tests';
			package: 'System-History-Tests';
			package: 'System-Localization-Tests';
			baseline: 'Settings' with: [ spec loads: #Tests ];
			package: 'Text-Diff-Tests';
			package: 'Tool-Diff-Tests';
			package: 'Tool-ExternalBrowser-Tests';
			baseline: 'BasicTools' with: [ spec loads: #( 'Tests' ) ];
			baseline: 'ToolProjects' with: [ spec loads: #( 'Tests' ) ];
			package: 'Tools-CodeNavigation-Tests';
			package: 'Tools-Tests';
			package: 'Zinc-Resource-Meta-Tests';
			package: 'Zinc-HTTP-Examples';
			package: 'Zinc-Tests';
			package: 'System-Identification-Tests';
			package: 'Transcript-NonInteractive-Tests';
			package: 'PharoDocComment-Tests' "standalone" ]
]
