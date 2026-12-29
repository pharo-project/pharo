"
I'm responsible of managing arguments given to the image.
I then run the appropriate actions if any.
I provide core functionalities to implement a command line handler that can replace the current one.
"
Class {
	#name : 'CommandLineHandler',
	#superclass : 'Object',
	#instVars : [
		'commandLine',
		'session',
		'stdout',
		'stderr',
		'hadPreferencesOverride'
	],
	#category : 'System-CommandLineHandler-Base',
	#package : 'System-CommandLineHandler',
	#tag : 'Base'
}

{ #category : 'instance creation' }
CommandLineHandler class >> commandLine: aCommandLine [

	^ self new
		commandLine: aCommandLine;
		yourself
]

{ #category : 'registration' }
CommandLineHandler class >> registerAsCommandLinehandler [

	SessionManager default in: [ :manager |
		manager
			register: (NamedSessionHandler forClassNamed: self name id: #commandLineHandler)
			inCategory: manager systemCategory ]
]

{ #category : 'password' }
CommandLineHandler class >> requireDeploymentPassword [

	^ true
]

{ #category : 'system startup' }
CommandLineHandler class >> startUp: isImageStarting [
	"only handle when launching a new image"
	isImageStarting ifFalse: [ ^ self ].

	Smalltalk session
		addDeferredStartupAction: [ self new activate ]
]

{ #category : 'activation' }
CommandLineHandler >> activate [

	"Do not redefine this method in subclasses. Use #activateCommand for command specific code"
	self parseGeneralOptions.
	
	[ self activateAndHandleExit ]
		forkAt: Processor userSchedulingPriority
		named: 'Commandline handler process'
]

{ #category : 'activation' }
CommandLineHandler >> activateAndHandleExit [

	[
		self checkDeploymentPassword.
		self activateCommand ]
		on: Exit
		do: [ :exit | self handleExit: exit ]
]

{ #category : 'activation' }
CommandLineHandler >> activateCommand [

	self subclassResponsibility 
]

{ #category : 'password' }
CommandLineHandler >> checkDeploymentPassword [

	| manager providedPassword |
	manager := self passwordManager.
	(manager isNil or: [ manager hasPasswordSet not ]) ifTrue: [
		self stripDeploymentPasswordArguments.
		^ self ].
	providedPassword := self stripDeploymentPasswordArguments.
	self requiresDeploymentPassword ifFalse: [ ^ self ].
	providedPassword ifNil: [
		^ self failDeploymentPasswordWith: 'This command line is protected by a password' ].
	(manager isMatchingPassword: providedPassword) ifFalse: [
		^ self failDeploymentPasswordWith: 'ERROR: Wrong password.' ]
]

{ #category : 'accessing' }
CommandLineHandler >> commandLine [ 

	^ commandLine ifNil: [ commandLine := CommandLineArguments new ]
]

{ #category : 'accessing' }
CommandLineHandler >> commandLine: aCommandLineArguments [

	commandLine := aCommandLineArguments
]

{ #category : 'exiting' }
CommandLineHandler >> exitFailure: aMessage [
	self hasSessionChanged
		ifTrue: [ ^ self ].
	Exit signalFailure: aMessage
]

{ #category : 'exiting' }
CommandLineHandler >> exitSuccess [
	self hasSessionChanged
		ifTrue: [ ^ self ].
	Exit signalSuccess
]

{ #category : 'password' }
CommandLineHandler >> failDeploymentPasswordWith: aMessage [

	self stderr
		nextPutAll: aMessage;
		lf.
	[ self stderr flush ] on: MessageNotUnderstood do: [ :err | err return ].
	self exitFailure: ''
]

{ #category : 'activation' }
CommandLineHandler >> handleExit: exit [

	self isInteractiveSession ifFalse: [ ^ exit pass ]. "We are in interactive mode"
	self hasDeploymentPasswordProtection ifTrue: [
		^ self quitInteractiveSession ].
	exit isSuccess ifFalse: [ ^ Error signal: exit messageText ].

	InformativeNotification signal: 'Command line successfully finished'
]

{ #category : 'password' }
CommandLineHandler >> hasDeploymentPasswordProtection [

	^ self passwordManager
		ifNil: [ false ]
		ifNotNil: [ :manager | manager hasPasswordSet ]
]

{ #category : 'private' }
CommandLineHandler >> hasPreferencesFileOptionIn: arguments [

	^ arguments anySatisfy: [ :arg |
		arg = '--preferences-file' or: [ arg beginsWith: '--preferences-file=' ] ]
]

{ #category : 'testing' }
CommandLineHandler >> hasSessionChanged [
	"check whether the session has changed since the commandline handler as been created"

	^ session ~~ Smalltalk session
]

{ #category : 'initialization' }
CommandLineHandler >> initialize [
	super initialize.
	session := Smalltalk session.
	hadPreferencesOverride := false
]

{ #category : 'testing' }
CommandLineHandler >> isInteractiveAndNoArguments [
	"WARNING: should be used after general options are parsed"

	^ self isInteractiveSession and: [ self commandLine hasArguments not ]
]

{ #category : 'testing' }
CommandLineHandler >> isInteractiveSession [

	^ SmalltalkImage current isInteractive
]

{ #category : 'parsing' }
CommandLineHandler >> parseGeneralOptions [

	| filteredArguments |
	hadPreferencesOverride := self hasPreferencesFileOptionIn: self commandLine arguments.
	filteredArguments := BasicPharoOptionsHandler currentOptionHandler handle: self commandLine arguments.
	self commandLine arguments: filteredArguments
]

{ #category : 'password' }
CommandLineHandler >> passwordManager [

	^ (self class environment at: #CommandLinePasswordManager ifAbsent: [ ^ nil ]) current
]

{ #category : 'private' }
CommandLineHandler >> quitInteractiveSession [

	^ SmalltalkImage current snapshot: false andQuit: true
]

{ #category : 'password' }
CommandLineHandler >> requiresDeploymentPassword [

	hadPreferencesOverride ifTrue: [ ^ true ].
	self isInteractiveAndNoArguments ifTrue: [ ^ false ].
	^ self class requireDeploymentPassword
]

{ #category : 'accessing' }
CommandLineHandler >> stderr [

	"install the line end conversion and initialize the converter"
	^ stderr ifNil: [ stderr := VTermOutputDriver stderr ]
]

{ #category : 'accessing' }
CommandLineHandler >> stdout [ 

	"install the line end conversion and initialize the converter"
	^ stdout ifNil: [ stdout := VTermOutputDriver stdout ]
]

{ #category : 'password' }
CommandLineHandler >> stripDeploymentPasswordArguments [
	| stream provided stripped |
	self passwordManager ifNotNil: [ :manager |
		| extracted |
		extracted := manager extractDeploymentPasswordFrom: self commandLine arguments.
		self commandLine arguments: extracted second.
		^ extracted first ].
	stream := self commandLine arguments readStream.
	provided := nil.
	stripped := OrderedCollection new.
	[ stream atEnd ] whileFalse: [
		| arg |
		arg := stream next.
		(arg beginsWith: '--deploymentPassword=')
			ifTrue: [ provided := arg allButFirst: '--deploymentPassword=' size ]
			ifFalse: [
				arg = '--deploymentPassword'
					ifTrue: [ provided := stream atEnd ifFalse: [ stream next ] ]
					ifFalse: [ stripped add: arg ] ] ].
	self commandLine arguments: stripped asArray.
	^ provided
]
