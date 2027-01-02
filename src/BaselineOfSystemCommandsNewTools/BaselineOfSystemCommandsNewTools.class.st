"
I load the system commands that open tools of NewTools: the editor of scopes, and the dialog that asks where to file out.

I am a separate baseline because these tools use Calypso, and Calypso uses the system commands.
"
Class {
	#name : 'BaselineOfSystemCommandsNewTools',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSystemCommandsNewTools',
	#package : 'BaselineOfSystemCommandsNewTools'
}

{ #category : 'baselines' }
BaselineOfSystemCommandsNewTools >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Calypso' with: [ spec loads: #( 'SystemBrowser' ) ];
			baseline: 'NewTools' with: [
				spec
					repository: self newToolsRepository;
					loads: #( 'NewTools-FileBrowser' 'NewTools-Scopes-Editor' ) ];
			baseline: 'SystemCommands' with: [ spec loads: #( 'Core' ) ].

		spec package: 'SystemCommands-NewTools' with: [ spec requires: #( 'Calypso' 'NewTools' 'SystemCommands' ) ] ]
]

{ #category : 'repository urls' }
BaselineOfSystemCommandsNewTools >> newToolsRepository [

	^ self class environment
		  at: #BaselineOfPharo
		  ifPresent: [ :baseline | baseline newToolsRepository ]
		  ifAbsent: [ 'github://pharo-spec/NewTools:Pharo15/src' ]
]
