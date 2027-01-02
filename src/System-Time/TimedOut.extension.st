Extension { #name : 'TimedOut' }

{ #category : '*System-Time' }
TimedOut >> valueTimeout: timeoutBlock orHeapLimit: heapLimitBlock [

	^ timeoutBlock value
]
