"
Common queue worker pool has in common queue. This makes that all the workers wait over the same queue 
"
Class {
	#name : 'TKTCommonQueueWorkerPool',
	#superclass : 'Object',
	#traits : 'TTaskScheduler - {#scheduleTaskExecution:}',
	#classTraits : 'TTaskScheduler classTrait',
	#instVars : [
		'poolMaxSize',
		'workers',
		'taskQueue',
		'failedTasks',
		'name',
		'mutex'
	],
	#category : 'TaskIt-Worker',
	#package : 'TaskIt',
	#tag : 'Worker'
}

{ #category : 'current' }
TKTCommonQueueWorkerPool class >> createDefault [
	^ self new
		name: 'CommonPool-' , UUID new asString;
		poolMaxSize: 4;
		yourself
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> cleanUpImageToStart [
	self stop.
	taskQueue removeAll.
	failedTasks removeAll.
	self start
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> ensureIsBeingWatched [
	TKTConfiguration watchDog ensureIsWatching: self
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> ensureIsWorking [
	mutex
		critical: [ failedTasks
				addAll:
					((self workers reject: #isRunning thenCollect: #currentTaskExecution)
						reject: #isNil).
			(workers reject: #isRunning)
				do: [ :w |
					[ w stop ]
						on: Error
						do: [  ].
					workers remove: w ].
			self privateManageWorkersBefore.
			self privateManageWorkersAfter ]
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> failedTasks [
	^ failedTasks copy
]

{ #category : 'initialization' }
TKTCommonQueueWorkerPool >> initialize [
	super initialize.
	workers := Set new.
	failedTasks := OrderedCollection new.
	taskQueue := AtomicSharedQueue new.
	mutex := Mutex new.
	self name: 'Worker' , self identityHash asString
]

{ #category : 'configuration' }
TKTCommonQueueWorkerPool >> isDebuggingCompatible [
	^ true
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> name [
	^ name
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> name: aString [
	name := aString
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> poolMaxSize: anInteger [
	mutex critical: [ poolMaxSize := anInteger ]
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> printOn: aStream [
	| freeWorkers |
	freeWorkers := self privateFreeWorkers.
	aStream
		nextPutAll: 'TKTCommonQueueWorkerPool(';
		nextPutAll: 'name:';
		nextPutAll: name;
		nextPutAll: 'poolMaxSize: ';
		print: poolMaxSize;
		nextPutAll: '; busyWorkers: ';
		print: workers size - freeWorkers size;
		nextPutAll: '; freeWorkers: ';
		print: freeWorkers size;
		nextPutAll: ')'
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateFreeWorkers [
	^ workers select: [ :each | each isRunning and: [ each isFree ] ]
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateManageWorkersAfter [
	| free toremove |
	toremove := workers reject: #isRunning.
	toremove do: [ :w |
		w stop.
		workers remove: w ].
	free := self privateFreeWorkers.
	taskQueue size > free size
		ifTrue: [ self privateSpawnWorkerIfNeeded ]
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateManageWorkersBefore [
	| free |
	free := self privateFreeWorkers.
	free size * 100 / (workers size max: 1) > 50
		ifTrue: [ self privateRemoveIdleWorkerIfNeeded ]
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateNewWorker [
	workers
		add:
			(TKTWorker new
				name: self name , ' Worker #' , (self size + 1) asString;
				taskQueue: taskQueue;
				start)
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateRemoveIdleWorkerIfNeeded [
	"Stop only a worker that waits for a task: it has none, and it gets none while I hold my mutex.
	A worker that was free a moment ago may have taken a task since then. Stopping it loses that task"

	self privateFreeWorkers size <= taskQueue size ifTrue: [ ^ self ].
	workers
		detect: [ :each | each isWaitingForTask ]
		ifFound: [ :worker |
			workers remove: worker.
			worker stop ]
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> privateScheduleTaskExecutionFromCriticalArea: aTaskExecution [
	taskQueue nextPut: aTaskExecution
]

{ #category : 'private' }
TKTCommonQueueWorkerPool >> privateSpawnWorkerIfNeeded [
	workers size < poolMaxSize
		ifTrue: [ self privateNewWorker ]
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> purge [
	taskQueue removeAll
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> reset [
	mutex
		critical: [ self purge.
			workers do: #restart ]
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> scheduleTaskExecution: aTaskExecution [
	mutex
		critical: [ self ensureIsBeingWatched.
			self privateManageWorkersBefore.
			self privateScheduleTaskExecutionFromCriticalArea: aTaskExecution.
			self privateManageWorkersAfter ]
]

{ #category : 'accessing' }
TKTCommonQueueWorkerPool >> size [
	^ workers size
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> start [
	self ensureIsBeingWatched
]

{ #category : 'public - mutexed' }
TKTCommonQueueWorkerPool >> stop [
	TKTConfiguration watchDog stopWatching: self.
	mutex
		critical: [ workers do: #stop.
			workers removeAll ]
]

{ #category : 'accessing' }
TKTCommonQueueWorkerPool >> taskQueueSize [
	^ taskQueue size
]

{ #category : 'public' }
TKTCommonQueueWorkerPool >> workers [
	^ workers copy
]
