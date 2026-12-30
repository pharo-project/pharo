"
I am an abstract class providing some support to Pharo commands available from command-line.
"
Class {
	#name : 'ClapPharoApplication',
	#superclass : 'ClapApplication',
	#instVars : [
		'originalImagePath',
		'renamedImageFile',
		'renamedChangesFile',
		'renameSession'
	],
	#category : 'Clap-Core-Pharo-Integration',
	#package : 'Clap-Core',
	#tag : 'Pharo-Integration'
}

{ #category : 'adding' }
ClapPharoApplication class >> addKeepAliveOptionTo: aCommandSpec [

	aCommandSpec addFlag: #keepAlive description: 'Keep the image running after the command terminates'
]

{ #category : 'adding' }
ClapPharoApplication class >> addNoQuitOptionTo: aCommandSpec [

	aCommandSpec addFlag: #'no-quit' description: '[deprecated] keep the image running without activating any other command line handler'
]

{ #category : 'adding' }
ClapPharoApplication class >> addNoSaveFlagTo: aCommandSpec [
	aCommandSpec addFlag: #'no-save' description: 'Do not save the image after the command terminates'
]

{ #category : 'adding' }
ClapPharoApplication class >> addRenameOptionTo: aCommandSpec [

	aCommandSpec
		addFlag: #rename
		withPositional: #NAME
		description: 'Rename the image as <NAME> before running the command'
]

{ #category : 'adding' }
ClapPharoApplication class >> addSaveFlagTo: aCommandSpec [
	aCommandSpec addFlag: #save description: 'Save the image after the command terminates'
]

{ #category : 'command line' }
ClapPharoApplication class >> commandSpecification [
	^ (ClapRoot id: #clap)
		description: 'Pharo command line entry point.';
		commandClass: self;
		canonicalName: '<subcommand>';
		addHelp;
		add: ClapCommandSpec forHelp;
		addFlag: #'no-default-preferences' description: 'do not load any preferences from the default locations';
		addFlag: #'preferences-file' withPositional: #'FILE' description: 'load the preferences from the given <FILE>';
		addFlag: #version description: 'print the version for the image and the vm';

		" for now, flags are defined in subcommands
		addFlag: #save description: 'Save the image after the command terminates';
		addFlag: #noSave description: 'Do not save the image even if the command is stateful';
		addFlag: #rename 
			description: 'Rename the image as <NAME> before running the command' 
			positionalSpec: [ :spec | spec identifier: #NAME];
		addFlag: #keepAlive description: 'Keep the image running after the command terminates';"
		yourself
]

{ #category : 'private' }
ClapPharoApplication >> applyRenameTo: rawName [

	| image newNameWithoutSuffix targetImageFile targetChangesFile |
	image := SmalltalkImage current.
	newNameWithoutSuffix := image stripImageExtensionFrom: rawName.
	(self isValidRenameTarget: newNameWithoutSuffix) ifFalse: [
		^ self exitFailure: 'Invalid image name: ' , rawName ].
	targetImageFile := image fileForImageNamed: newNameWithoutSuffix.
	targetChangesFile := (image imageDirectory resolve: newNameWithoutSuffix) , 'changes'.
	targetImageFile = image imageFile resolve ifTrue: [ ^ self ].
	self
		validateRenameFilesFor: rawName
		imageFile: targetImageFile
		changesFile: targetChangesFile.
	self
		switchImage: image
		to: newNameWithoutSuffix
		imageFile: targetImageFile
		changesFile: targetChangesFile
]

{ #category : 'private' }
ClapPharoApplication >> cleanupUnsavedRename [

	| changesToDelete |
	(renamedChangesFile isNotNil and: [
		 renameSession == SmalltalkImage current session and: [
			 renamedImageFile exists not ] ])
		ifFalse: [ ^ self ].
	changesToDelete := renamedChangesFile.
	renamedChangesFile := nil.
	SmalltalkImage current changeImagePathTo: originalImagePath.
	changesToDelete ensureDelete
]

{ #category : 'execution' }
ClapPharoApplication >> doNotQuitImage [ 

	self context doNotObeyExits
]

{ #category : 'execution' }
ClapPharoApplication >> execute [

	(self hasFlag: #version) 
		ifTrue: [ self runPharoVersionCommand ]
]

{ #category : 'execution' }
ClapPharoApplication >> executeOrPrintHelp [

	^ [ self executeWithRenameExitCleanup: [ super executeOrPrintHelp ] ]
		  ensure: [ self shouldQuit ifTrue: [ self cleanupUnsavedRename ] ]
]

{ #category : 'private' }
ClapPharoApplication >> executeWithRenameExitCleanup: aBlock [

	^ [
		  aBlock
			  on: UnhandledException
			  do: [ :exception |
				  (self shouldCleanupOnUnhandledException: exception) ifTrue: [
					  self cleanupUnsavedRename ].
				  exception pass ] ]
		  on: Exit
		  do: [ :exception |
			  self shouldCleanupOnExit ifTrue: [ self cleanupUnsavedRename ].
			  exception pass ]
]

{ #category : 'private - printing' }
ClapPharoApplication >> inform: aString [

	self outputStreamDo: [ :out | out << aString << OSPlatform current lineEnding ]
]

{ #category : 'testing' }
ClapPharoApplication >> isValidRenameTarget: newNameWithoutSuffix [

	| lastSeparatorIndex lastSegment |
	newNameWithoutSuffix ifNil: [ ^ false ].
	lastSeparatorIndex := (newNameWithoutSuffix lastIndexOf: $/) max:
		                      (newNameWithoutSuffix lastIndexOf: $\).
	lastSegment := newNameWithoutSuffix allButFirst: lastSeparatorIndex.
	^ lastSegment isNotEmpty and: [
		  lastSegment ~= '.' and: [ lastSegment ~= '..' ] ]
]

{ #category : 'private' }
ClapPharoApplication >> pharoVersionContext [
	
	"To avoid a hard dependency on ClapPharoVersion, we instead re-run the matching with arguments 
	that should end in the ClapPharoVersion subcommand"
	
	^ (ClapContext specification: context specification)
		arguments: #('printVersion' '--full');
		setStdio: context stdio;
		match;
		validateAll;
		yourself
]

{ #category : 'execution' }
ClapPharoApplication >> prepareImage [

	self
		positional: #rename
		ifPresent: [ :rename | self applyRenameTo: rename value ]
]

{ #category : 'execution' }
ClapPharoApplication >> prepareImageAndExit [

	self prepareImage.
	self shouldQuit ifFalse: [ self doNotQuitImage ]
]

{ #category : 'execution' }
ClapPharoApplication >> runPharoVersionCommand [
	
	self pharoVersionContext command executeOrPrintHelp
]

{ #category : 'execution' }
ClapPharoApplication >> saveSessionIfAsked [

	self shouldSave ifTrue: [ Smalltalk saveSession ]
]

{ #category : 'testing' }
ClapPharoApplication >> shouldCleanupOnExit [

	^ self shouldQuit or: [ self context shouldObeyExit ]
]

{ #category : 'testing' }
ClapPharoApplication >> shouldCleanupOnUnhandledException: anUnhandledException [

	SmalltalkImage current isInteractive ifTrue: [ ^ false ].
	^ (UnhandledError handles: anUnhandledException) not or: [
		  (Warning handles: anUnhandledException exception) not ]
]

{ #category : 'testing' }
ClapPharoApplication >> shouldQuit [
	^ ((self hasFlag: #keepAlive) or: [ self hasFlag: #'no-quit' ]) not
]

{ #category : 'testing' }
ClapPharoApplication >> shouldSave [
	^ self hasFlag: #save
]

{ #category : 'private' }
ClapPharoApplication >> switchImage: image to: newNameWithoutSuffix imageFile: targetImageFile changesFile: targetChangesFile [

	originalImagePath := image imagePath.
	renameSession := image session.
	targetImageFile parent ensureCreateDirectory.
	SourcesManager current imageMovedWithNewName: newNameWithoutSuffix.
	image changeImagePathTo: targetImageFile fullName.
	renamedImageFile := targetImageFile.
	renamedChangesFile := targetChangesFile
]

{ #category : 'private' }
ClapPharoApplication >> validateRenameFilesFor: rawName imageFile: targetImageFile changesFile: targetChangesFile [

	(targetImageFile isDirectory or: [ targetChangesFile isDirectory ]) ifTrue: [
		^ self exitFailure: 'Invalid image name: ' , rawName ].
	targetImageFile exists ifTrue: [
		^ self exitFailure: 'Image already exists: ' , targetImageFile fullName ].
	targetChangesFile exists ifTrue: [
		^ self exitFailure: 'Changes file already exists: ' , targetChangesFile fullName ]
]
