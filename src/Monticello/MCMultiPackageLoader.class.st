"
I am deprecated: use `MCPackageLoader`, which now does the checks across packages that I used to do.
"
Class {
	#name : 'MCMultiPackageLoader',
	#superclass : 'MCPackageLoader',
	#category : 'Monticello-Loading',
	#package : 'Monticello',
	#tag : 'Loading'
}

{ #category : 'testing' }
MCMultiPackageLoader class >> isDeprecated [

	^ true
]
