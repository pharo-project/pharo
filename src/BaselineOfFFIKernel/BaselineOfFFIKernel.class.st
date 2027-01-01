"
I load the kernel of the foreign function interface (FFI-Kernel): external addresses, structures and platform strings such as Win32WideString.

Core: FFI-Kernel.
"
Class {
	#name : 'BaselineOfFFIKernel',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfFFIKernel',
	#package : 'BaselineOfFFIKernel'
}

{ #category : 'baselines' }
BaselineOfFFIKernel >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec package: 'FFI-Kernel'.

		spec group: 'Core' with: #( 'FFI-Kernel' ) ]
]
