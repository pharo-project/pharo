"
I am a package loader for several packages.
My superclass now does the checks across packages that I used to do. I only stay for the code that uses my name: use `MCPackageLoader` instead.
"
Class {
	#name : 'MCMultiPackageLoader',
	#superclass : 'MCPackageLoader',
	#category : 'Monticello-Loading',
	#package : 'Monticello',
	#tag : 'Loading'
}
