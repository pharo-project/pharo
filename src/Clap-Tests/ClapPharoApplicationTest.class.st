Class {
	#name : 'ClapPharoApplicationTest',
	#superclass : 'ClapPharoCommandsTest',
	#instVars : [
		'systemVersion'
	],
	#category : 'Clap-Tests-Integration',
	#package : 'Clap-Tests',
	#tag : 'Integration'
}

{ #category : 'private' }
ClapPharoApplicationTest >> newRenameTestSpecWithBlock [

	| cmdClass spec |
	cmdClass := ClapPharoApplication newAnonymousSubclass.
	cmdClass addInstVarNamed: 'onRun'.
	cmdClass addInstVarNamed: 'quitFlag'.
	cmdClass compile: 'shouldQuit ^ quitFlag ifNil: [ true ]'.
	cmdClass compile: 'execute
		self prepareImageAndExit.
		onRun value'.
	spec := ClapCommandSpec id: #sampleCmd.
	spec commandClass: cmdClass.
	ClapPharoApplication addRenameOptionTo: spec.
	^ spec
]

{ #category : 'private' }
ClapPharoApplicationTest >> performTest [ 

	SystemVersion useCurrent: systemVersion during: [ super performTest ]
]

{ #category : 'running' }
ClapPharoApplicationTest >> setUp [
	super setUp.
	systemVersion := SystemVersion
		                 major: '14'
		                 minor: '0'
		                 patch: '0'
		                 suffix: 'SNAPSHOT'
		                 build: '99'
		                 commitHash: '0142ce1f581a7d5641c6c0b56f2051304710047c'
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testCanPrintPharoVersion [

	context := ClapContext withPragmaCommands specification activateWith: #( '--version' ).

	self assertSuccess.
	self
		assert: self outputString trimBoth
		equals: '[version] ''Pharo14.0.0'' ''Pharo-14.0.0+SNAPSHOT.build.99.sha.0142ce1f581a7d5641c6c0b56f2051304710047c (64 Bit)'''
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrepareImageCleansUpUnsavedChangesOnUnhandledError [

	| image spec tempDir originalImagePath targetBase expectedChangesFile quitFlags |
	image := SmalltalkImage current.
	originalImagePath := image imagePath.
	spec := self newRenameTestSpecWithBlock.
	quitFlags := image isInteractive
		             ifTrue: [ #( true ) ]
		             ifFalse: [ #( true false ) ].
	tempDir := FileLocator temp / ('clap-rename-err-' , UUID new asString).
	[
		targetBase := (tempDir / 'sub' / 'RenamedImage.image') fullName.
		expectedChangesFile := (tempDir / 'sub' / 'RenamedImage.changes') resolve.
		quitFlags do: [ :quitFlag |
			{
				([ UnhandledError signalForException: ZeroDivide new ] -> UnhandledError).
				([ Halt new signal ] -> Halt) } do: [ :failureCase |
				| app |
				app := (spec activationWith: { 'sampleCmd'. '--rename'. targetBase }) command.
				app instVarNamed: #quitFlag put: quitFlag.
				app instVarNamed: #onRun put: failureCase key.
				self should: [ app executeOrPrintHelp ] raise: failureCase value.
				self deny: expectedChangesFile exists.
				self assert: image imagePath equals: originalImagePath ] ] ]
		ensure: [
			image changeImagePathTo: originalImagePath.
			tempDir exists ifTrue: [ tempDir ensureDeleteAll ] ]
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrepareImageDoesNotRevertRenameOnUnhandledWarning [

	| image spec tempDir originalImagePath targetBase expectedImageFile expectedChangesFile afterWarning app |
	image := SmalltalkImage current.
	originalImagePath := image imagePath.
	afterWarning := nil.
	spec := self newRenameTestSpecWithBlock.
	tempDir := FileLocator temp / ('clap-rename-warn-' , UUID new asString).
	[
		targetBase := (tempDir / 'sub' / 'RenamedImage.image') fullName.
		expectedImageFile := (tempDir / 'sub' / 'RenamedImage.image') resolve.
		expectedChangesFile := (tempDir / 'sub' / 'RenamedImage.changes') resolve.
		app := (spec activationWith: { 'sampleCmd'. '--rename'. targetBase }) command.
		app instVarNamed: #onRun put: [
			UnhandledError signalForException: Warning new.
			afterWarning := image imageFile resolve -> expectedChangesFile exists ].
		[ app executeOrPrintHelp ]
			on: UnhandledError
			do: [ :err | err resume ].
		self assert: afterWarning key equals: expectedImageFile.
		self assert: afterWarning value.
		self deny: expectedChangesFile exists.
		self assert: image imagePath equals: originalImagePath ]
		ensure: [
			image changeImagePathTo: originalImagePath.
			tempDir exists ifTrue: [ tempDir ensureDeleteAll ] ]
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrepareImageRejectsExistingImageOrChangesFile [

	| spec tempDir existingChanges app |
	spec := ClapCommandSpec id: #sampleCmd.
	spec commandClass: ClapPharoApplication.
	ClapPharoApplication addRenameOptionTo: spec.
	tempDir := FileLocator temp / ('clap-rename-existing-' , UUID new asString).
	[
		tempDir ensureCreateDirectory.
		existingChanges := tempDir / 'ExistingTarget.changes'.
		existingChanges writeStreamDo: [ :stream | stream nextPutAll: 'keep-me' ].
		app := (spec activationWith: {
				        'sampleCmd'.
				        '--rename'.
				        (tempDir / 'ExistingTarget') fullName }) command.
		self should: [ app prepareImage ] raise: Exit.
		self assert: existingChanges contents equals: 'keep-me' ]
		ensure: [ tempDir exists ifTrue: [ tempDir ensureDeleteAll ] ]
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrepareImageRejectsInvalidRenameTarget [

	| spec |
	spec := ClapCommandSpec id: #sampleCmd.
	spec commandClass: ClapPharoApplication.
	ClapPharoApplication addRenameOptionTo: spec.

	#( '' '.image' '.' '..' 'subdir/' 'subdir/..' ) do: [ :invalidName |
		| app |
		app := (spec activationWith: { 'sampleCmd'. '--rename'. invalidName }) command.
		self should: [ app prepareImage ] raise: Exit ]
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrepareImageRenamesImageAndCleansUpUnsavedChangesOnQuit [

	| image spec tempDir originalImagePath targetBase app expectedImageFile expectedChangesFile observedDuringExecute |
	image := SmalltalkImage current.
	originalImagePath := image imagePath.
	observedDuringExecute := nil.
	spec := self newRenameTestSpecWithBlock.
	tempDir := FileLocator temp / ('clap-rename-test-' , UUID new asString).
	[
		targetBase := (tempDir / 'sub' / 'RenamedImage.image') fullName.
		expectedImageFile := (tempDir / 'sub' / 'RenamedImage.image') resolve.
		expectedChangesFile := (tempDir / 'sub' / 'RenamedImage.changes') resolve.
		app := (spec activationWith: { 'sampleCmd'. '--rename'. targetBase }) command.
		app instVarNamed: #onRun put: [
			observedDuringExecute := image imageFile resolve -> expectedChangesFile exists ].
		app executeOrPrintHelp.
		self assert: observedDuringExecute key equals: expectedImageFile.
		self assert: observedDuringExecute value.
		self deny: expectedChangesFile exists.
		self assert: image imagePath equals: originalImagePath ]
		ensure: [
			image changeImagePathTo: originalImagePath.
			tempDir exists ifTrue: [ tempDir ensureDeleteAll ] ]
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testPrintPharoVersionWhenNopharoVersionCommandAvailable [

	context := ClapPharoApplication commandSpecification activateWith: #( '--version' ).

	self assertFailure.
	self
		assert: (self errorString beginsWith: 'Error: Unrecognized arguments: printVersion, --full')
		description: 'Error string does not contain Unrecognized arguments'.
]

{ #category : 'tests' }
ClapPharoApplicationTest >> testRenameOptionAcceptsNamePositionalArgument [

	| spec activation app |
	spec := ClapCommandSpec id: #sampleCmd.
	spec commandClass: ClapPharoApplication.
	ClapPharoApplication addRenameOptionTo: spec.
	activation := spec activationWith: #( 'sampleCmd' '--rename' 'RenamedImage' ).
	app := activation command.
	self assert: (app positional: #rename) equals: 'RenamedImage'
]
