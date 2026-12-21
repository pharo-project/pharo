"
I am a test library using the SameThread runner
"
Class {
	#name : 'TFTestLibraryUsingSameThreadRunner',
	#superclass : 'FFILibrary',
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'accessing - platform' }
TFTestLibraryUsingSameThreadRunner >> calloutAPIClass [

	^ TFCalloutAPI
]

{ #category : 'accessing - platform' }
TFTestLibraryUsingSameThreadRunner >> macLibraryName [

	^ FFIMacLibraryFinder findLibrary: 'libTestLibrary.dylib'
]

{ #category : 'accessing - platform' }
TFTestLibraryUsingSameThreadRunner >> unix64LibraryName [

	^ FFIUnix64LibraryFinder findLibrary: 'libTestLibrary.so'
]

{ #category : 'accessing - platform' }
TFTestLibraryUsingSameThreadRunner >> win32LibraryName [

	^ FFIWindowsLibraryFinder findLibrary: 'TestLibrary.dll'
]
