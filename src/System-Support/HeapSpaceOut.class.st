"
I am signalled when a block makes the heap grow beyond its limit.

I am signalled and caught by BlockClosure>>#valueWithinMilliseconds:withinHeapLimit:onTimeout:onHeapLimit:, and I am not intended to be used elsewhere. See also TimedOut.
"
Class {
	#name : 'HeapSpaceOut',
	#superclass : 'Notification',
	#category : 'System-Support-Exceptions',
	#package : 'System-Support',
	#tag : 'Exceptions'
}

{ #category : 'exception handling' }
HeapSpaceOut >> valueTimeout: timeoutBlock orHeapLimit: heapLimitBlock [

	^ heapLimitBlock value
]
