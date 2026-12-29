"
I'm responsible to manage the default image options.

Usage: [<subcommand>] [--help] [--copyright] [--version] [--list] [ --no-quit ]
	--help       print this help message
	--copyright  print the copyrights
	--version    print the version for the image and the vm
	--list       list a description of all active command line handlers
	--no-quit    keep the image running without activating any other command line handler
	--deploymentPassword   if a password needs to be used by the user to launch the command
	--readWriteAccessMode, --readOnlyAccessMode, --writeOnlyAccessMode, --disabledAccessMode
	             specify disk access mode, read-write mode as default
	<subcommand> a valid subcommand in --list
	
	Preference File Modification:
	--preferences-file   load the preferences from the given <FILE>
	--no-default-preferences    do not load any preferences from the default locations
	
Documentation:
A PharoCommandLineHandler handles default command line arguments and options.
The PharoCommandLineHandler is activated before all other handlers. 
It first checks if another handler is available. If so it will activate the found handler.
"
Class {
	#name : 'PharoOptionsHandler',
	#superclass : 'BasicPharoOptionsHandler',
	#classVars : [
		'ShouldIgnorePreferences'
	],
	#category : 'StartupPreferences',
	#package : 'StartupPreferences'
}

{ #category : 'class initialization' }
PharoOptionsHandler class >> initialize [

	CurrentOptionsHandler := self
]

{ #category : 'accessing' }
PharoOptionsHandler class >> shouldIgnorePreferences [
	"If this variable is at true, command lines will not load preferences, even if the command line specify directly a preferences file. This is useful to deploy applications with proprietary code."

	^ ShouldIgnorePreferences ifNil: [ ShouldIgnorePreferences := false ]
]

{ #category : 'accessing' }
PharoOptionsHandler class >> shouldIgnorePreferences: anObject [
	ShouldIgnorePreferences := anObject
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> canLoadPreferences [
	| manager extracted |
	manager := CommandLinePasswordManager current.
	manager hasPasswordSet ifFalse: [ ^ true ].
	(self isOverridingPreferences not and: [
		 SmalltalkImage current isInteractive and: [ self filteredArguments isEmpty ] ])
		ifTrue: [ ^ true ].
	extracted := manager extractDeploymentPasswordFrom: self arguments.
	^ extracted first isNotNil and: [ manager isMatchingPassword: extracted first ]
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> changePreferences [

	self isOverridingPreferences ifFalse: [ ^ self ].

	StartupPreferencesLoader default load: self preferencesFiles
]

{ #category : 'accessing' }
PharoOptionsHandler >> filteredArguments [
	| baseArgs stream filtered prefix |
	baseArgs := super filteredArguments.
	baseArgs ifEmpty: [ ^ baseArgs ].
	prefix := self preferencesFileArgument , '='.
	stream := baseArgs readStream.
	filtered := OrderedCollection new: baseArgs size.
	[ stream atEnd ] whileFalse: [
		| arg |
		arg := stream next.
		(arg = self noDefaultPreferencesArgument or: [ arg beginsWith: prefix ]) ifFalse: [
			arg = self preferencesFileArgument
				ifTrue: [ (stream atEnd not and: [ (stream peek beginsWith: '--') not ]) ifTrue: [ stream next ] ]
				ifFalse: [ filtered add: arg ] ] ].
	^ filtered asArray
]

{ #category : 'execution' }
PharoOptionsHandler >> handlePharoArguments [
	"If the command line is configured to force the omission of preferences, or if password protection is active without a valid deployment password, skip loading preferences. Still filter preferences flags so downstream handlers do not receive them."

	(self shouldIgnorePreferences not and: [ self canLoadPreferences ]) ifTrue: [
			self isChangingPreferences
				ifTrue: [ self changePreferences ]
				ifFalse: [ self runPreferences ] ].

	^ super handlePharoArguments
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> isChangingPreferences [

	^ self isOverridingPreferences or: [ self isOmittingPreferences ]
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> isOmittingPreferences [
	
	self arguments ifEmpty: [ ^ false ].

	^ self arguments includes: self noDefaultPreferencesArgument
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> isOverridingPreferences [
	| prefixWithEquals |
	self arguments ifEmpty: [ ^ false ].
	prefixWithEquals := self preferencesFileArgument , '='.
	^ self arguments anySatisfy: [ :arg |
		arg = self preferencesFileArgument or: [ arg beginsWith: prefixWithEquals ] ]
]

{ #category : 'accessing' }
PharoOptionsHandler >> noDefaultPreferencesArgument [

	^ '--no-default-preferences'
]

{ #category : 'accessing' }
PharoOptionsHandler >> preferencesFile [

	^ self preferencesFiles
		ifEmpty: [ self error: 'No --preferences-file option found' ]
		ifNotEmpty: #first
]

{ #category : 'accessing' }
PharoOptionsHandler >> preferencesFileArgument [

	^ '--preferences-file'
]

{ #category : 'accessing' }
PharoOptionsHandler >> preferencesFiles [
	| prefix stream files |
	prefix := self preferencesFileArgument , '='.
	stream := self arguments readStream.
	files := OrderedCollection new.
	[ stream atEnd ] whileFalse: [
		| arg |
		arg := stream next.
		(arg beginsWith: prefix)
			ifTrue: [ files add: (self validatedPreferencesFilePath: (arg allButFirst: prefix size)) ]
			ifFalse: [
				arg = self preferencesFileArgument ifTrue: [
					stream atEnd ifTrue: [ self error: 'Missing file argument for --preferences-file' ].
					files add: (self validatedPreferencesFilePath: stream next) ] ] ].
	^ files asArray
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> runPreferences [

	SettingsManager resumeSystemSettings.
	StartupPreferencesLoader default loadFromDefaultLocations
]

{ #category : 'accessing' }
PharoOptionsHandler >> shouldIgnorePreferences [
	^ self class shouldIgnorePreferences
]

{ #category : 'private - preferences' }
PharoOptionsHandler >> validatedPreferencesFilePath: filePath [
	(filePath isEmpty or: [ filePath beginsWith: '--' ])
		ifTrue: [ self error: 'Missing file argument for --preferences-file' ].
	^ filePath asFileReference
]
