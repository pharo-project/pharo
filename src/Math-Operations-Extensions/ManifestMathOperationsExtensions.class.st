"
I add to the numbers the math that the kernel does not need to run, such as trigonometry, logarithms, roots, prime numbers, factorials and the comparison of floats with a tolerance (`closeTo:`).
I only hold extension methods, on the classes of `Kernel` and on `SequenceableCollection`.

`BaselineOfKernel` puts me in its group `AdditionalPackages`: the bootstrap loads me over the first image.
"
Class {
	#name : 'ManifestMathOperationsExtensions',
	#superclass : 'PackageManifest',
	#category : 'Math-Operations-Extensions-Manifest',
	#package : 'Math-Operations-Extensions',
	#tag : 'Manifest'
}
