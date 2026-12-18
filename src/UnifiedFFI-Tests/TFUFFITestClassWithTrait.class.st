Class {
	#name : 'TFUFFITestClassWithTrait',
	#superclass : 'FFILibrary',
	#traits : 'TFFITraitForTest',
	#classTraits : 'TFFITraitForTest classTrait',
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'accessing - platform' }
TFUFFITestClassWithTrait >> macLibraryName [

	^ FFIMacLibraryFinder findLibrary: 'libTestLibrary.dylib'
]

{ #category : 'accessing' }
TFUFFITestClassWithTrait >> shortCallout [

	^ self ffiCall: #(int shortCallout())
]

{ #category : 'accessing - platform' }
TFUFFITestClassWithTrait >> unix32LibraryName [

	^ FFIUnix32LibraryFinder findLibrary: 'libTestLibrary.so'
]

{ #category : 'accessing - platform' }
TFUFFITestClassWithTrait >> unix64LibraryName [

	^ FFIUnix64LibraryFinder findLibrary: 'libTestLibrary.so'
]

{ #category : 'accessing - platform' }
TFUFFITestClassWithTrait >> win32LibraryName [

	^ FFIWindowsLibraryFinder findLibrary: 'TestLibrary.dll'
]
