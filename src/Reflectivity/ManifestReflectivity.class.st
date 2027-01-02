"
I add behavior to running code without changing its source: a `MetaLink`, put on a node of the syntax tree of a method, sends a message when this node runs.

## Entry points

```smalltalk
| link |
link := MetaLink new
	metaObject: [ 'isZero is called' traceNewLine ];
	selector: #value;
	control: #before.
(Point >> #isZero) ast link: link.
(0 @ 0) isZero.
link uninstall
```

- `control:` places the link before, after or instead of the node. `arguments:` names what the link passes: the value, the receiver, the node, the context and so on.
- `uninstall`, sent to the link, removes it from everywhere.
- A link can also be put on a variable, or only for one object.

## Interactions with other packages

*Depends on*: `AST-Core` for the nodes, `OpalCompiler-Core` to compile the methods with their links, and `Instrumentation` so that a link does not call itself for ever.

*Used by*: `DebugPoints` for the breakpoints and the watchpoints, `Coverage` and `RottenTestsFinder`.

The icons that show the links in the code are in `Reflectivity-Tools`.

## Extension points

A subclass of `RFReification` adds a kind of argument that a link can ask for.

## Platform and loading

`BaselineOfReflectivity` ends the loading with a change in the cache of `AST-Core`: a method with links then answers the tree that holds them.
"
Class {
	#name : 'ManifestReflectivity',
	#superclass : 'PackageManifest',
	#category : 'Reflectivity-Manifest',
	#package : 'Reflectivity',
	#tag : 'Manifest'
}
