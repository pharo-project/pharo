"
I read and change an object without sending it a message: its class, its instance variables, its indexed fields.
A tool needs this for objects that answer their messages in their own way, such as proxies. It ignores the protection that an object has over its own state, so do not use it in ordinary code.

`MirrorPrimitives` holds all my messages, on its class side. They call the primitives of the virtual machine.
"
Class {
	#name : 'ManifestReflectionMirrorsPrimitives',
	#superclass : 'PackageManifest',
	#category : 'ReflectionMirrors-Primitives-Manifest',
	#package : 'ReflectionMirrors-Primitives',
	#tag : 'Manifest'
}
