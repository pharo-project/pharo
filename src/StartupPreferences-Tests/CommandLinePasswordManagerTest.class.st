"
A CommandLinePasswordManagerTest is a test class for testing the behavior of CommandLinePasswordManager
"
Class {
	#name : 'CommandLinePasswordManagerTest',
	#superclass : 'TestCase',
	#instVars : [
		'passwordManager',
		'previousGlobalManager'
	],
	#category : 'StartupPreferences-Tests-Utilities',
	#package : 'StartupPreferences-Tests',
	#tag : 'Utilities'
}

{ #category : 'running' }
CommandLinePasswordManagerTest >> setUp [
	super setUp.
	previousGlobalManager := CommandLinePasswordManager classVarNamed: #Instance.
	CommandLinePasswordManager classVarNamed: #Instance put: CommandLinePasswordManager new.
	passwordManager := CommandLinePasswordManager new
]

{ #category : 'running' }
CommandLinePasswordManagerTest >> tearDown [
	CommandLinePasswordManager classVarNamed: #Instance put: previousGlobalManager.
	super tearDown
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testCannotChangeNumberOfIterationsWhenPasswordIsSet [
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: 1.
	self should: [ passwordManager numberOfHashIterations: 2 ] raise: Error
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testCannotChangePepperWhenPasswordIsSet [
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: 'test' numberOfHashIterations: nil.
	self should: [ passwordManager hashingPepper: 'test2' ] raise: Error
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testCliHandlerBlocksProtectedCommandWithoutOrWithWrongPassword [
	| nonInteractiveClass interactiveClass errStream handler exited exitSuccess quitCount |
	quitCount := 0.
	nonInteractiveClass := ClapCommandLineHandler newAnonymousSubclass
		compile: 'isInteractiveSession ^ false';
		compile: 'quitInteractiveSession self error: ''Must not quit in headless mode''';
		yourself.
	interactiveClass := ClapCommandLineHandler newAnonymousSubclass
		addInstVarNamed: 'onQuit';
		compile: 'onQuit: aBlock onQuit := aBlock';
		compile: 'isInteractiveSession ^ true';
		compile: 'quitInteractiveSession ^ onQuit value';
		yourself.

	CommandLinePasswordManager protectCommandLinesByPasswordWith: 'S3cr=tPass'.

	"1. Missing --deploymentPassword in headless mode -> rejected with Exit failure"
	errStream := String new writeStream.
	handler := nonInteractiveClass commandLine:
		(CommandLineArguments withArguments: #( 'eval' '21 + 21' )).
	handler instVarNamed: #stderr put: errStream.
	exited := false.
	exitSuccess := true.
	[ handler activateAndHandleExit ]
		on: Exit
		do: [ :ex |
			exited := true.
			exitSuccess := ex isSuccess ].
	self assert: exited.
	self deny: exitSuccess.
	self assert: (errStream contents includesSubstring: 'protected by a password').

	"2. Wrong --deploymentPassword in headless mode -> rejected with Exit failure"
	errStream := String new writeStream.
	handler := nonInteractiveClass commandLine:
		(CommandLineArguments withArguments: #( 'eval' '21 + 21' '--deploymentPassword=WrongPass' )).
	handler instVarNamed: #stderr put: errStream.
	exited := false.
	exitSuccess := true.
	[ handler activateAndHandleExit ]
		on: Exit
		do: [ :ex |
			exited := true.
			exitSuccess := ex isSuccess ].
	self assert: exited.
	self deny: exitSuccess.
	self assert: (errStream contents includesSubstring: 'Wrong password').

	"2b. Wrong --deploymentPassword in interactive mode -> triggers quitInteractiveSession without opening IDE"
	errStream := String new writeStream.
	handler := interactiveClass commandLine:
		(CommandLineArguments withArguments: #( 'eval' '21 + 21' '--deploymentPassword=WrongPass' )).
	handler instVarNamed: #stderr put: errStream.
	handler instVarNamed: #onQuit put: [ quitCount := quitCount + 1 ].
	handler activateAndHandleExit.
	self assert: quitCount equals: 1.
	self assert: (errStream contents includesSubstring: 'Wrong password').

	"3. Correct --deploymentPassword=... (including '=' in password) -> stripped and allowed"
	errStream := String new writeStream.
	handler := nonInteractiveClass commandLine:
		(CommandLineArguments withArguments: #( '--deploymentPassword=S3cr=tPass' 'eval' 'self' )).
	handler instVarNamed: #stderr put: errStream.
	handler checkDeploymentPassword.
	self assert: handler commandLine arguments equals: #( 'eval' 'self' ).

	"4. Space-separated --deploymentPassword <pw> -> stripped and allowed"
	handler := nonInteractiveClass commandLine:
		(CommandLineArguments withArguments: #( 'eval' 'self' '--deploymentPassword' 'S3cr=tPass' )).
	handler instVarNamed: #stderr put: errStream.
	handler checkDeploymentPassword.
	self assert: handler commandLine arguments equals: #( 'eval' 'self' )
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testCustomCommandOptingOutOfDeploymentPassword [
	| customHandlerClass customHandler blockedHandler publicAppClass publicSpec clapHandlerClass clapHandler blockedClapHandler |
	customHandlerClass := CommandLineHandler newAnonymousSubclass.
	customHandlerClass compile: 'activateCommand ^ self'.
	customHandlerClass classSide compile: 'requireDeploymentPassword ^ false'.

	publicAppClass := ClapApplication newAnonymousSubclass.
	publicAppClass classSide compile: 'requireDeploymentPassword ^ false'.
	publicSpec := (ClapCommandSpec id: #publicStatus)
		commandClass: publicAppClass;
		yourself.
	clapHandlerClass := ClapCommandLineHandler newAnonymousSubclass.
	clapHandlerClass
		addInstVarNamed: 'customSpec';
		compile: 'newClapContext ^ (ClapContext specification: customSpec) arguments: self commandLine arguments; yourself'.

	CommandLinePasswordManager protectCommandLinesByPasswordWith: 'DeploySecret'.

	"1. CommandLineHandler subclass opting out via #requireDeploymentPassword ^ false"
	customHandler := customHandlerClass commandLine:
		(CommandLineArguments withArguments: #( 'public-cmd' )).
	self deny: customHandler requiresDeploymentPassword.
	customHandler checkDeploymentPassword.

	"Even an opted-out CommandLineHandler MUST require the password when --preferences-file was passed"
	blockedHandler := customHandlerClass commandLine:
		(CommandLineArguments withArguments: #( '--preferences-file=evil.st' 'public-cmd' )).
	blockedHandler instVarNamed: #stderr put: String new writeStream.
	blockedHandler instVarNamed: #hadPreferencesOverride put: true.
	self assert: blockedHandler requiresDeploymentPassword.
	self should: [ blockedHandler checkDeploymentPassword ] raise: Exit.

	"2. ClapApplication subclass opting out via #requireDeploymentPassword ^ false"
	clapHandler := clapHandlerClass commandLine:
		(CommandLineArguments withArguments: #( 'publicStatus' )).
	clapHandler instVarNamed: #customSpec put: publicSpec.
	self deny: clapHandler requiresDeploymentPassword.
	clapHandler checkDeploymentPassword.

	"Even an opted-out ClapApplication MUST require the password when --preferences-file was passed"
	blockedClapHandler := clapHandlerClass commandLine:
		(CommandLineArguments withArguments: #( 'publicStatus' )).
	blockedClapHandler instVarNamed: #customSpec put: publicSpec.
	blockedClapHandler instVarNamed: #stderr put: String new writeStream.
	blockedClapHandler instVarNamed: #hadPreferencesOverride put: true.
	self assert: blockedClapHandler requiresDeploymentPassword.
	self should: [ blockedClapHandler checkDeploymentPassword ] raise: Exit
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testHasPasswordSet [
	self deny: passwordManager hasPasswordSet.
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: nil.
	self assert: passwordManager hasPasswordSet
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testHashingPepper [
	| hashWithPreviousPepper |
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: 'pepper' numberOfHashIterations: nil.
	hashWithPreviousPepper := passwordManager passwordHash.
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: 'notSalt' numberOfHashIterations: nil.
	self deny: hashWithPreviousPepper equals: passwordManager passwordHash
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testIsMatchingPassword [
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: nil.
	self assert: (passwordManager isMatchingPassword: 'test')
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testNumberOfHashIterations [
	| hashWithOneIteration |
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: 1.
	hashWithOneIteration := passwordManager passwordHash.
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: 2.
	self deny: hashWithOneIteration equals: passwordManager passwordHash
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testPasswordDoesNotStorePasswordInClear [
	passwordManager password: 'test'.
	self deny: passwordManager passwordHash equals: 'test'
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testPharoOptionsHandlerDoesNotLoadPreferencesFileWithoutValidPassword [
	| canaryFile prefFile |
	canaryFile := FileReference newTempFilePrefix: 'pharo-pw-pref-canary-' suffix: '.tmp'.
	canaryFile ensureDelete.
	prefFile := FileReference newTempFilePrefix: 'pharo-pw-pref-' suffix: '.st'.
	[
		prefFile writeStreamDo: [ :out |
			out nextPutAll: ('{1} asFileReference writeStreamDo: [ :s | s nextPutAll: ''PWNED'' ].' format: { canaryFile fullName printString }) ].
		CommandLinePasswordManager protectCommandLinesByPasswordWith: 'DeploySecret'.

		PharoOptionsHandler handle: { '--preferences-file=' , prefFile fullName. 'eval'. '1+1' }.
		self deny: canaryFile exists.

		PharoOptionsHandler handle: { '--preferences-file=' , prefFile fullName. '--deploymentPassword=Wrong'. 'eval'. '1+1' }.
		self deny: canaryFile exists.

		PharoOptionsHandler handle: { '--preferences-file=' , prefFile fullName. '--deploymentPassword=DeploySecret'. 'eval'. '1+1' }.
		self assert: canaryFile exists ]
		ensure: [
			canaryFile ensureDelete.
			prefFile ensureDelete ]
]

{ #category : 'tests' }
CommandLinePasswordManagerTest >> testRemovePasswordProtection [
	passwordManager protectCommandLinesByPasswordWith: 'test' pepper: nil numberOfHashIterations: nil.
	self assert: passwordManager hasPasswordSet.
	passwordManager removePasswordProtection.
	self deny: passwordManager hasPasswordSet
]
