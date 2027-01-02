"
I display a set of progress indicator in a list.
Special care is taken to update the view while the rest of the UI process is blocked.

Reset.
SystemProgressMorph reset.

Examples.
self show: 'Doing...' from: 500 to: 600 during: [ :bar |
	500 to: 600 do: [ :x | 
		bar current: x.
		(Delay forMilliseconds: 20) wait 
		""Just to slow it down so we can see what's going on"" ] ].

self show: 'Doing...' from: 0 to: 50 during: [ :bar |
	0 to: 50 do: [ :x | 
		bar increment.
		bar label: x asString.
		(Delay forMilliseconds: 20) wait ""Just to slow it down so we can see what's going on"" ] ].
"
Class {
	#name : 'SystemProgressMorph',
	#superclass : 'BorderedMorph',
	#traits : 'TAbleToRotate + TMorphicWidget',
	#classTraits : 'TAbleToRotate classTrait + TMorphicWidget classTrait',
	#instVars : [
		'lock',
		'lastRefresh'
	],
	#classVars : [
		'RefreshDelay',
		'UniqueInstance'
	],
	#classInstVars : [
		'horizontalPosition',
		'verticalPosition'
	],
	#category : 'Morphic-Widgets-ProgressBar',
	#package : 'Morphic-Widgets',
	#tag : 'ProgressBar'
}

{ #category : 'cleanup' }
SystemProgressMorph class >> cleanUp [
	self reset
]

{ #category : 'defaults' }
SystemProgressMorph class >> defaultRefreshDelay [

	^ 200
]

{ #category : 'enabling/disabling' }
SystemProgressMorph class >> disable [

	self disableOn: Job jobAnnouncer
]

{ #category : 'enabling/disabling' }
SystemProgressMorph class >> disableOn: aJobAnnouncer [

	aJobAnnouncer unsubscribe: self
]

{ #category : 'enabling/disabling' }
SystemProgressMorph class >> enable [

	self enableOn: Job jobAnnouncer
]

{ #category : 'enabling/disabling' }
SystemProgressMorph class >> enableOn: aJobAnnouncer [
	"Show the progress of the jobs aJobAnnouncer announces"

	aJobAnnouncer when: JobStart send: #startJob: to: self.
	aJobAnnouncer when: JobEnd send: #endJob: to: self.
	aJobAnnouncer when: JobChange send: #updateJob: to: self
]

{ #category : 'job subscription' }
SystemProgressMorph class >> endJob: aJobEnd [

	self uniqueInstance bars ifNotEmpty: [ :bars | self uniqueInstance close: bars last ]
]

{ #category : 'examples' }
SystemProgressMorph class >> example [
	"SystemProgressMorph example"
	'Progress'
		displayProgressFrom: 0 to: 1000
		during: [:bar | 0 to: 1000 do: [:i | bar current: i. (Delay forMilliseconds: 2) wait]]
]

{ #category : 'examples' }
SystemProgressMorph class >> exampleChangeLabel [
	"SystemProgressMorph exampleChangeLabel"
	| classes |
	classes := self environment allClasses copyFrom: 1 to: 100.
	'InitialLabel'
		displayProgressFrom: 0 to: classes size
		during: [:bar | 1 to: classes size do: [:i |
				bar current: i.
				bar label: i printString, '/', classes size printString, ' ', (classes at: i) printString.
				(Delay forMilliseconds: 100) wait]]
]

{ #category : 'accessing' }
SystemProgressMorph class >> horizontalPosition [
	^ horizontalPosition ifNil: [ horizontalPosition := 0 ]
]

{ #category : 'accessing' }
SystemProgressMorph class >> horizontalPosition: aFloat [
	"0.0: left ... 1.0: right"
	horizontalPosition := aFloat.
	self uniqueInstance reposition
]

{ #category : 'class initialization' }
SystemProgressMorph class >> initialize [
	"SystemProgressMorph initialize"

	self reset
]

{ #category : 'accessing' }
SystemProgressMorph class >> refreshDelay [
	"Answer the minimum number of milliseconds between two redraws of the progress bars while a job blocks the UI process. Each redraw can wait for the screen to refresh, so a short delay slows the job down."

	^ RefreshDelay ifNil: [ RefreshDelay := self defaultRefreshDelay ]
]

{ #category : 'accessing' }
SystemProgressMorph class >> refreshDelay: aNumberOfMilliseconds [

	RefreshDelay := aNumberOfMilliseconds
]

{ #category : 'class initialization' }
SystemProgressMorph class >> reset [
	<script>
	UniqueInstance ifNotNil: [ UniqueInstance delete ].
	UniqueInstance := nil
]

{ #category : 'settings' }
SystemProgressMorph class >> settingOn: aBuilder [
	"By returning only numbers, the settings do not give enough information so that we can reposition well the the progres bar. For now we tweak the number."

	<systemsettings>
	(aBuilder group: #progress)
		label: 'Progress Bar';
		description: 'Progress Bar settings';
		parentName: #morphic;
		with: [
				(aBuilder pickOne: #horizontalPosition)
					target: self;
					getSelector: #horizontalPosition;
					setSelector: #horizontalPosition:;
					label: 'Horizontal progress indicator position';
					domainValues: {
							('left' -> 0).
							('middle' -> 0.5).
							('right' -> 0.88) }.

				(aBuilder pickOne: #verticalPosition)
					target: self;
					getSelector: #verticalPosition;
					setSelector: #verticalPosition:;
					defaultValue: 0;
					label: 'Vertical progress indicator position';
					domainValues: {
							('bottom' -> 0.95).
							('middle' -> 0.5).
							('top' -> 0) }.

				(aBuilder range: #refreshDelay)
					target: self;
					defaultValue: self defaultRefreshDelay;
					label: 'Refresh delay (ms)';
					description: 'Minimum time between two redraws of a progress bar while a job blocks the UI. A longer delay makes such jobs faster, but the bar less smooth.';
					range: (0 to: 1000 by: 10) ]
]

{ #category : 'instance creation' }
SystemProgressMorph class >> show: aJob [

	^ self uniqueInstance show: aJob
]

{ #category : 'instance creation' }
SystemProgressMorph class >> show: aString from: startNumber to: endNumber [
	self flag: #pharoFixMe.
	"When we go from Exceptions to announcements, delete this and use show:from:to:during:"

	^ self uniqueInstance show: aString from: startNumber to: endNumber
]

{ #category : 'instance creation' }
SystemProgressMorph class >> show: aString from: startNumber to: endNumber during: aBlock [
	self flag: #pharoFixMe.
	"When we go from Exceptions to announcements, this will be the primary entry point"

	^ self uniqueInstance
		show: aString
		from: startNumber
		to: endNumber
		during: aBlock
]

{ #category : 'job subscription' }
SystemProgressMorph class >> startJob: aJobStart [

	self show: aJobStart job
]

{ #category : 'instance creation' }
SystemProgressMorph class >> uniqueInstance [

	^ UniqueInstance ifNil: [ UniqueInstance := self new ]
]

{ #category : 'job subscription' }
SystemProgressMorph class >> updateJob: aJobChange [

	self uniqueInstance bars ifNotEmpty: [ :bars | bars last progress: aJobChange progress label: aJobChange title ]
]

{ #category : 'accessing' }
SystemProgressMorph class >> verticalPosition [
	^ verticalPosition ifNil: [ verticalPosition := 0 ]
]

{ #category : 'accessing' }
SystemProgressMorph class >> verticalPosition: fraction [
	"0.0: top ... 1.0: bottom"
	verticalPosition := fraction.
	self uniqueInstance reposition
]

{ #category : 'private' }
SystemProgressMorph >> addItemShowing: aJob [

	lock critical: [ | item items |
		item := JobProgressMorph job: aJob.
		items := self bars size.
		items < 10 ifTrue: [
			self addMorphBack: item.
			self resize ].
		^ item ]
]

{ #category : 'private' }
SystemProgressMorph >> addItemShowing: aString from: startNumber to: endNumber [

	lock critical: [ | item items |
		item := SystemProgressItemMorph labeled: aString from: startNumber to: endNumber.
		items := self bars size.
		items < 10 ifTrue: [
			self addMorphBack: item.
			self recenter ].
		^ item ]
]

{ #category : 'private' }
SystemProgressMorph >> bars [

	^ self submorphs
]

{ #category : 'private' }
SystemProgressMorph >> close: aSystemProgressItemMorph [

	self bars isEmpty ifTrue: [ ^ self ].

	lock critical: [
		aSystemProgressItemMorph delete.
		self bars size = 0 ifTrue: [
			self width: 0.
			self delete ] ].

	self refresh
]

{ #category : 'submorphs - add/remove' }
SystemProgressMorph >> dismissViaHalo [

	self class reset
]

{ #category : 'initialization' }
SystemProgressMorph >> initialize [

	super initialize.
	lock := Semaphore forMutualExclusion.
	lastRefresh := 0.
	self
		setDefaultParameters;
		setProperty: #morphicLayerNumber toValue: self morphicLayerNumber;
		layoutPolicy: TableLayout new;
		listDirection: #topToBottom;
		cellPositioning: #topCenter;
		cellInset: 5;
		listCentering: #center;
		hResizing: #rigid;
		vResizing: #shrinkWrap;
		layoutInset: 10@6;
		minWidth: 150.
	self position: 10@20
]

{ #category : 'accessing' }
SystemProgressMorph >> lastRefresh [

        ^ lastRefresh ifNil: [ lastRefresh := 0 ]
]

{ #category : 'private' }
SystemProgressMorph >> maxBarWidth [

	^ self bars inject: 0 into: [ :max :next | next minExtent x max: max ]
]

{ #category : 'initialization' }
SystemProgressMorph >> morphicLayerNumber [
	"progress morphs are behind menus and balloons, but in front of most other stuff"
	^self valueOfProperty: #morphicLayerNumber ifAbsent: [ 12 ]
]

{ #category : 'opening' }
SystemProgressMorph >> preOpenInWorld: aWorld [

	self width: 200.
	self resize
]

{ #category : 'updating' }
SystemProgressMorph >> recenter [
	self reposition
]

{ #category : 'updating' }
SystemProgressMorph >> refresh [
	"We may be blocking the UI thread, and thus have to draw the world ourselves when necessary"
	lastRefresh := Time millisecondClockValue.
	self morphicUIManager uiProcess == Processor activeProcess
		ifTrue: [ self currentWorld doOneCycleNow]
]

{ #category : 'private' }
SystemProgressMorph >> reposition [
	"Calculate the proper position.
	Pay attention this repositioning only works when the morph is already been displayed."

	| xPos yPos margin |
	margin := 20.
	xPos := self currentWorld width - self fullBounds width
	        - (2 * margin).
	xPos := xPos * self class horizontalPosition + margin.
	yPos := self currentWorld height - self fullBounds height
	        - (2 * margin).
	yPos := yPos * self class verticalPosition + margin.
	self
		align: self fullBounds topLeft
		with: self currentWorld topLeft + (5 @ 20) + (xPos @ yPos).
	self refresh
]

{ #category : 'updating' }
SystemProgressMorph >> resize [

	| newWidth |
	newWidth := self maxBarWidth + 50 max: self width.
	self width: newWidth
]

{ #category : 'initialization' }
SystemProgressMorph >> setDefaultParameters [

	self theme setSystemProgressMorphDefaultParameters: self
]

{ #category : 'private' }
SystemProgressMorph >> show: aJob [
	| progressMorph |
	self flag: #pharoFixMe.	"When we go from Exceptions to announcements, delete this and use show:from:to:during:"

	progressMorph := self addItemShowing: aJob.

	self openInWorld.
	self updateWidth.

	^ progressMorph
]

{ #category : 'private' }
SystemProgressMorph >> show: aString from: startNumber to: endNumber [
	| progressMorph |
	self flag: #pharoFixMe.	"When we go from Exceptions to announcements, delete this and use show:from:to:during:"
	self openInWorld.
	progressMorph := self addItemShowing: aString from: startNumber to: endNumber.
	self
		refresh;
		reposition.
	^ progressMorph
]

{ #category : 'private' }
SystemProgressMorph >> show: aString from: startNumber to: endNumber during: aBlock [

	| progressMorph result |
	self openInWorld.
	progressMorph := self addItemShowing: aString from: startNumber to: endNumber.

	self
		refresh;
		reposition.

	[ result := progressMorph do: aBlock ] ensure: [ self close: progressMorph ].
	^ result
]

{ #category : 'updating' }
SystemProgressMorph >> update: aSymbol [

	| msRefreshRate isTimeForRefresh |

	aSymbol == #width
		ifTrue: [ self updateWidth ].


	msRefreshRate := self class refreshDelay.
	isTimeForRefresh := Time millisecondClockValue - self lastRefresh >= msRefreshRate.
	(self isInWorld and: [ isTimeForRefresh ]) ifFalse: [ ^ self ].

	self refresh
]

{ #category : 'updating' }
SystemProgressMorph >> updateColor [
	"Callback from theme"

	self theme preferGradientFill ifFalse: [ ^ self ].
	self fillStyle: self theme progressFillStyle
]

{ #category : 'updating' }
SystemProgressMorph >> updateProgressValue [
]

{ #category : 'updating' }
SystemProgressMorph >> updateWidth [

	self resize
]
