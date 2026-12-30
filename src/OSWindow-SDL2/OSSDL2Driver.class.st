"
A window driver used for running things using SDL2 library
"
Class {
	#name : 'OSSDL2Driver',
	#superclass : 'OSWindowDriver',
	#instVars : [
		'inputSemaphore',
		'globalListeners',
		'eventFilter',
		'eventLoopRunner'
	],
	#classVars : [
		'JoystickMap',
		'SharedEventLoopRunner',
		'WindowMap',
		'WindowMapMutex'
	],
	#pools : [
		'SDL2Constants'
	],
	#category : 'OSWindow-SDL2-Base',
	#package : 'OSWindow-SDL2',
	#tag : 'Base'
}

{ #category : 'accessing' }
OSSDL2Driver class >> allWindows [

	self ensureWindowMap.
	^ WindowMapMutex critical: [ WindowMap values ]
]

{ #category : 'private' }
OSSDL2Driver class >> ensureWindowMap [

	WindowMapMutex class == Mutex
		ifFalse: [ WindowMapMutex := Mutex new ].
	WindowMap ifNil: [ WindowMap := WeakValueDictionary new ]
]

{ #category : 'testing' }
OSSDL2Driver class >> eventLoopProcess [

	^ self sharedEventLoopRunner process
]

{ #category : 'testing' }
OSSDL2Driver class >> isSuitable [

	^ SDL2 isAvailable
]

{ #category : 'accessing' }
OSSDL2Driver class >> sharedEventLoopRunner [
	"The runner of the event loop shared by the windows of the image"

	^ SharedEventLoopRunner ifNil: [ SharedEventLoopRunner := OSSDL2EventLoopRunner new ]
]

{ #category : 'events' }
OSSDL2Driver >> afterMainPharoWindowCreated: osWindow [

	OSPlatform current sdlPlatform
		afterMainPharoWindowCreated: osWindow
]

{ #category : 'events' }
OSSDL2Driver >> afterSetWindowTitle: windowTitle onWindow: osWindow [

	OSPlatform current sdlPlatform
		afterSetWindowTitle: windowTitle onWindow: osWindow
]

{ #category : 'events' }
OSSDL2Driver >> beforeMainPharoWindowClosed: osWindow [

	OSPlatform current sdlPlatform
		beforeMainPharoWindowClosed: osWindow
]

{ #category : 'private' }
OSSDL2Driver >> closeRemovedController: index [
	"TODO: What should I do here?"

	
]

{ #category : 'private' }
OSSDL2Driver >> closeRemovedJoystick: index [
	"TODO: What should I do here?"

	
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> createWindowWithAttributes: attributes osWindow: osWindow [
	| flags handle aBackendWindow glAttributes x y |

	flags := attributes visible ifTrue: [ SDL_WINDOW_SHOWN ] ifFalse: [ SDL_WINDOW_HIDDEN ].
	attributes fullscreen ifTrue: [ flags := flags | SDL_WINDOW_FULLSCREEN_DESKTOP ].
	attributes borderless ifTrue: [ flags := flags | SDL_WINDOW_BORDERLESS ].
	flags := flags | SDL_WINDOW_ALLOW_HIGHDPI.

	" Set the OpenGL attributes."
	glAttributes := attributes glAttributes.
	glAttributes ifNotNil: [
		flags := flags | SDL_WINDOW_OPENGL.
		self setGLAttributes: glAttributes ].

	"Get the actual initial position value."
	x := attributes x.
	y := attributes y.
	attributes windowCentered ifTrue: [
		x := SDL_WINDOWPOS_CENTERED.
		y := SDL_WINDOWPOS_CENTERED ].

	"Extra creation flags"
	attributes resizable ifTrue: [
		flags := flags | SDL_WINDOW_RESIZABLE ].

	attributes maximized ifTrue: [
		flags := flags | SDL_WINDOW_MAXIMIZED ].

	attributes minimized ifTrue: [
		flags := flags | SDL_WINDOW_MINIMIZED ].

	"Create the window"
	WindowMapMutex critical: [
		handle := SDL2 createWindow: attributes title
			x: x
			y: y
			width: attributes width
			height: attributes height
			flags: flags.

		aBackendWindow := OSSDL2BackendWindow newWithHandle: handle attributes: attributes.
		aBackendWindow osWindow: osWindow.
		self registerWindow: aBackendWindow.

		"The OSWindow handle has to be set inside of this critical section to avoid losing some events such as expose."
		osWindow setJustCreatedHandle: aBackendWindow.
	].

	^ aBackendWindow
]

{ #category : 'events - processing' }
OSSDL2Driver >> dispatchEvent: mappedEvent [

	| window windowId |
	windowId := mappedEvent windowID.
	windowId ifNil: [ ^ self sendEventWithoutWindow: mappedEvent ].
	(windowId = 0 and: [ mappedEvent class == SDL_DropEvent ])
		ifTrue: [ ^ self sendEventWithoutWindow: mappedEvent ].

	self class ensureWindowMap.
	window := WindowMapMutex critical: [
		WindowMap at: windowId ifAbsent: [ nil ] ].
	window ifNil: [
		mappedEvent class == SDL_DropEvent
			ifTrue: [ ^ self sendEventWithoutWindow: mappedEvent ].
		^ nil ].

	^ window handleNewSDLEvent: mappedEvent
]

{ #category : 'events - processing' }
OSSDL2Driver >> ensureEventLoop [

	"Make sure an event loop is running.
	If there is already an event loop, do nothing"

	self eventLoopRunner ensureRunning: [ self eventLoop ]
]

{ #category : 'events - processing' }
OSSDL2Driver >> evaluateUserInterrupt: anSDLEvent [

	anSDLEvent isUserInterrupt
		ifTrue: [ UserInterruptHandler new handleUserInterrupt ]
]

{ #category : 'accessing' }
OSSDL2Driver >> eventFilter [

	^ eventFilter ifNil: [ eventFilter := OSSDLPasteEventFilter new next: self; yourself ]
]

{ #category : 'events - processing' }
OSSDL2Driver >> eventLoop [
	| event session |
	event := SDL_Event new.
	session := Smalltalk session.

	[ session == Smalltalk session]
	whileTrue: [
		[ (SDL2 pollEvent: event) > 0 ]
		whileTrue: [ self processEvent: event ].

		(Delay forMilliseconds: 5) wait ]
]

{ #category : 'accessing' }
OSSDL2Driver >> eventLoopProcess [

	^ self eventLoopRunner process
]

{ #category : 'accessing' }
OSSDL2Driver >> eventLoopRunner [
	"The runner of my event loop: the image's one unless I was given another"

	^ eventLoopRunner ifNil: [ self class sharedEventLoopRunner ]
]

{ #category : 'accessing' }
OSSDL2Driver >> eventLoopRunner: anEventLoopRunner [

	eventLoopRunner := anEventLoopRunner
]

{ #category : 'events - processing' }
OSSDL2Driver >> forceNewEventLoop [

	"Force the (re)creation of an event loop.
	If one was available, shut it down first.
	Start a new event loop afterwards"

	self eventLoopRunner restartRunning: [ self eventLoop ]
]

{ #category : 'initialization' }
OSSDL2Driver >> initialize [
	inputSemaphore := Semaphore new.
	globalListeners := WeakSet new.
	self
		initializeWindowMap;
		initializeJoystickMap.
	SDL2
"		initVideo;
		initJoystick;
		initGameController;
"		initEverything
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> initializeJoystickMap [

	JoystickMap ifNil: [
		JoystickMap := Dictionary new.
	]
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> initializeWindowMap [

	self class ensureWindowMap
]

{ #category : 'global events' }
OSSDL2Driver >> isGameController: joystickIndex [
	^ (JoystickMap at: joystickIndex ifAbsent: [ ^ false ]) isGameController
]

{ #category : 'private' }
OSSDL2Driver >> openAddedController: index [
	| controller |
	controller := SDL2 gameControllerOpen: index.
	JoystickMap at: index put: controller
]

{ #category : 'private' }
OSSDL2Driver >> openAddedJoystick: index [
	| joystick |
	joystick := SDL2 joystickOpen: index.
	JoystickMap at: index put: joystick
]

{ #category : 'events - processing' }
OSSDL2Driver >> processEvent: sdlEvent [

	| mappedEvent |
	[
		mappedEvent := sdlEvent mapped.
		self evaluateUserInterrupt: mappedEvent.
		self eventFilter dispatchEvent: mappedEvent
	] on: UnhandledException do: [ :err |
		"It is critical, that event handling keep running despite errors.
		Normally, any errors in event handling requires immediate attention and fixing"
		err freeze.
		[ err debug ] fork.
	 ]
]

{ #category : 'global events' }
OSSDL2Driver >> registerGlobalListener: globalListener [
	"This method registers a global event listener.
	Global event listeners are used to handle events that are not generate for a specific window.
	Joysticks use this kind of events.
	"
	globalListeners add: globalListener
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> registerWindow: aBackendWindow [

	self class ensureWindowMap.
	WindowMapMutex critical: [
		WindowMap at: aBackendWindow sdl2Window windowID put: aBackendWindow ]
]

{ #category : 'global events' }
OSSDL2Driver >> sendEventWithoutWindow: event [
	| converted windows |
	converted := event accept: self.
	converted ifNil: [ ^ self ].
	globalListeners do: [ :list | list handleEvent: converted ].
	self class ensureWindowMap.
	windows := WindowMapMutex critical: [ WindowMap values ].
	windows do: [ :window | window deliverGlobalEvent: converted ]
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> setGLAttributes: glAttributes [
	glAttributes majorVersion ifNotNil: [
		SDL2 glSetAttribute: SDL_GL_CONTEXT_MAJOR_VERSION value: glAttributes majorVersion.
	].
	glAttributes minorVersion ifNotNil: [
		SDL2 glSetAttribute: SDL_GL_CONTEXT_MINOR_VERSION value: glAttributes minorVersion.
	].
	glAttributes hasCompatibilityProfile ifTrue: [
		SDL2 glSetAttribute: SDL_GL_CONTEXT_PROFILE_MASK value: SDL_GL_CONTEXT_PROFILE_COMPATIBILITY
	].
	glAttributes hasCoreProfile ifTrue: [
		SDL2 glSetAttribute: SDL_GL_CONTEXT_PROFILE_MASK value: SDL_GL_CONTEXT_PROFILE_CORE
	].
	glAttributes hasESProfile ifTrue: [
		SDL2 glSetAttribute: SDL_GL_CONTEXT_PROFILE_MASK value: SDL_GL_CONTEXT_PROFILE_ES
	].

	SDL2 glSetAttribute: SDL_GL_RED_SIZE value: glAttributes redSize.
	SDL2 glSetAttribute: SDL_GL_BLUE_SIZE value: glAttributes blueSize.
	SDL2 glSetAttribute: SDL_GL_GREEN_SIZE value: glAttributes greenSize.
	SDL2 glSetAttribute: SDL_GL_ALPHA_SIZE value: glAttributes alphaSize.
	SDL2 glSetAttribute: SDL_GL_DEPTH_SIZE value: glAttributes depthSize.
	SDL2 glSetAttribute: SDL_GL_STENCIL_SIZE value: glAttributes stencilSize.
	SDL2 glSetAttribute: SDL_GL_DOUBLEBUFFER value: glAttributes doubleBuffer.
	SDL2 glSetAttribute: SDL_GL_FRAMEBUFFER_SRGB_CAPABLE value: glAttributes srgbFramebuffer asBit
]

{ #category : 'system startup' }
OSSDL2Driver >> shutDown: quitting [
	"Reset WindowMap and JoystickMap when shuting down (otherwise there will be handlers
	 remaining on restart)"

	quitting ifTrue: [
		WindowMap := nil.
		JoystickMap := nil ].

	self shutdownEventLoop
]

{ #category : 'events - processing' }
OSSDL2Driver >> shutdownEventLoop [

	"Kills the current event loop if any"

	self eventLoopRunner stop
]

{ #category : 'system startup' }
OSSDL2Driver >> startUp: resuming [

	resuming 
		ifTrue: [ self forceNewEventLoop ]
		ifFalse: [ self ensureEventLoop ]
]

{ #category : 'global events' }
OSSDL2Driver >> unregisterGlobalListener: globalListener [
	"This method registers a global event listener.
	Global event listeners are used to handle events that are not generate for a specific window.
	Joysticks use this kind of events.
	"
	globalListeners remove: globalListener
]

{ #category : 'window creation and deletion' }
OSSDL2Driver >> unregisterWindowWithId: windowId [

	self class ensureWindowMap.
	WindowMapMutex critical: [
		WindowMap removeKey: windowId ifAbsent: [ ] ].

	"Does it make sense to keep the SDL event loop process running even if no OSWindow is currently open ?"
	"WindowMap ifEmpty: [
		EventLoopProcess terminate.
		EventLoopProcess := nil.
	]."
]

{ #category : 'global events' }
OSSDL2Driver >> visitCommonEvent: event [
	^ nil
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerAxisEvent: joyEvent [
	^ OSJoyAxisEvent new
		which: joyEvent which;
		axis: joyEvent axis;
		mapped: true;
		hasMapping: true;
		value: joyEvent value
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerButtonDownEvent: joyEvent [
	^ OSJoyButtonDownEvent new
		which: joyEvent which;
		button: joyEvent button;
		mapped: true;
		hasMapping: true;
		pressed: true
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerButtonUpEvent: joyEvent [
	^ OSJoyButtonUpEvent new
		which: joyEvent which;
		button: joyEvent button;
		mapped: true;
		hasMapping: true;
		pressed: false
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerDeviceAddedEvent: controllerEvent [
	self openAddedController: controllerEvent which.
	^ OSJoyDeviceAddedEvent new
		which: controllerEvent which;
		mapped: true;
		hasMapping: true
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerDeviceRemappedEvent: controllerEvent [
	^ OSJoyDeviceRemappedEvent new
		which: controllerEvent which;
		mapped: true;
		hasMapping: true
]

{ #category : 'global events' }
OSSDL2Driver >> visitControllerDeviceRemovedEvent: controllerEvent [
	self closeRemovedController: controllerEvent which.
	^ OSJoyDeviceRemovedEvent new
		which: controllerEvent which;
		mapped: true;
		hasMapping: true
]

{ #category : 'global events' }
OSSDL2Driver >> visitDropEvent: dropEvent [
	| fileHandle fileName |
	fileHandle := dropEvent file.
	(fileHandle isNil or: [ fileHandle isNull ]) ifTrue: [ ^ nil ].
	fileName := [ fileHandle utf8StringFromCString ]
		ensure: [ SDL2 free: fileHandle ].
	^ OSWindowDropEvent new
		timestamp: dropEvent timestamp;
		filePath: fileName;
		yourself
]

{ #category : 'events - processing' }
OSSDL2Driver >> visitFingerDownEvent: event [
	^OSTouchActionPointerDownEvent new
			timestamp: event timestamp;
			deviceId: event touchId;
			fingerId: event fingerId;
			position: event x @ event y;
			delta: event dx @ event dy;
			pressure: event pressure;
			yourself
]

{ #category : 'events - processing' }
OSSDL2Driver >> visitFingerMotionEvent: event [
	^OSTouchActionPointerMoveEvent new
			timestamp: event timestamp;
			deviceId: event touchId;
			fingerId: event fingerId;
			position: event x @ event y;
			delta: event dx @ event dy;
			pressure: event pressure;
			yourself
]

{ #category : 'events - processing' }
OSSDL2Driver >> visitFingerUpEvent: event [
	^OSTouchActionPointerUpEvent new
			timestamp: event timestamp;
			deviceId: event touchId;
			fingerId: event fingerId;
			position: event x @ event y;
			delta: event dx @ event dy;
			pressure: event pressure;
			yourself
]

{ #category : 'global events' }
OSSDL2Driver >> visitJoyAxisEvent: joyEvent [
	^ OSJoyAxisEvent new
		which: joyEvent which;
		axis: joyEvent axis;
		hasMapping: (self isGameController: joyEvent which);
		mapped: false;
		value: joyEvent value
]

{ #category : 'global events' }
OSSDL2Driver >> visitJoyButtonDownEvent: joyEvent [
	^ OSJoyButtonDownEvent new
		which: joyEvent which;
		button: joyEvent button;
		hasMapping: (self isGameController: joyEvent which);
		mapped: false;
		pressed: true
]

{ #category : 'global events' }
OSSDL2Driver >> visitJoyButtonUpEvent: joyEvent [
	^ OSJoyButtonUpEvent new
		which: joyEvent which;
		button: joyEvent button;
		hasMapping: (self isGameController: joyEvent which);
		mapped: false;
		pressed: false
]

{ #category : 'global events' }
OSSDL2Driver >> visitJoyDeviceAddedEvent: joyEvent [
	(SDL2 isGameController: joyEvent which) ifFalse: [ self openAddedJoystick: joyEvent which ].
	^ OSJoyDeviceAddedEvent new
		which: joyEvent which;
		hasMapping: (self isGameController: joyEvent which);
		mapped: false
]

{ #category : 'global events' }
OSSDL2Driver >> visitJoyDeviceRemovedEvent: joyEvent [
	(SDL2 isGameController: joyEvent which) ifFalse: [ self closeRemovedJoystick: joyEvent which ].
	^ OSJoyDeviceRemovedEvent new
		which: joyEvent which;
		hasMapping: (self isGameController: joyEvent which);
		mapped: false
]

{ #category : 'global events' }
OSSDL2Driver >> visitQuitEvent: quitEvent [
	^ nil
]

{ #category : 'global events' }
OSSDL2Driver >> visitSystemWindowEvent: systemWindowEvent [

	systemWindowEvent isWindows ifFalse: [ ^ nil ].	

	systemWindowEvent windowsMessage isWTSessionChange 
		ifTrue: [ 
			^ OSPlatform current sdlPlatform handleWTSessionChange: 
				systemWindowEvent windowsMessage].


	systemWindowEvent windowsMessage isSysCommand ifTrue: [
			^ OSPlatform current sdlPlatform handleSystemCommand:
				systemWindowEvent windowsMessage ].

	^ nil
]
