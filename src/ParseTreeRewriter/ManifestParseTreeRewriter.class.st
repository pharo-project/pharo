"
I transform syntax trees with patterns: the code that matches a pattern is replaced by another pattern.

## Entry points

```smalltalk
| rewriter |
rewriter := OCParseTreeRewriter new.
rewriter replace: '`@receiver isNil not' with: '`@receiver isNotNil'.
rewriter executeTree: (OCParser parseExpression: 'self name isNil not').
rewriter tree formattedCode
```

## Interactions with other packages

*Depends on*: `AST-Core`, which holds the patterns and the search. I only add the replacement.

*Used by*: `Deprecation` to rewrite the callers of deprecated messages, `Refactoring-Core`, `Refactoring-Transformations`, `Refactoring-Critics` and `Traits`.

My tests are in `AST-Core-Tests`.
"
Class {
	#name : 'ManifestParseTreeRewriter',
	#superclass : 'PackageManifest',
	#category : 'ParseTreeRewriter-Manifest',
	#package : 'ParseTreeRewriter',
	#tag : 'Manifest'
}
