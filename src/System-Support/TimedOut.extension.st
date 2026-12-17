Extension { #name : 'TimedOut' }

{ #category : '*System-Support' }
TimedOut >> valueTimeout: timeoutBlock orHeapLimit: heapLimitBlock [

	^ timeoutBlock value
]
