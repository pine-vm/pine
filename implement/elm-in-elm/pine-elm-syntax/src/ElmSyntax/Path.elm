module ElmSyntax.Path exposing
    ( FilePath(..)
    , ModulePath(..)
    , ImportPath(..)
    , DeclarationPath(..)
    , FunctionPath(..)
    , SignaturePath(..)
    , ImplementationPath(..)
    , ConstructorPath(..)
    , ExprPath(..)
    , LetBindingPath(..)
    , BranchPath(..)
    , PatternPath(..)
    , TypePath(..)
    , SetterPath(..)
    , FieldPath(..)
    , ExposingPath(..)
    , ReferencePart(..)
    , isPrefixOf
    )

{-| Range-free addresses shared by abstract syntax and its originating concrete
syntax. Each constructor takes only the paths allowed underneath it. Name,
qualifier, and documentation selections are terminal constructors, not
operations that can be applied to arbitrary paths.

Lists use zero-based `Int` indices. Lookup checks their bounds, the syntax
variant at each position, and the presence of optional syntax. Parentheses are
transparent. Record setters use name and occurrence because abstract syntax
sorts them by name without reordering duplicates.

-}


type FilePath
    = WholeFile
    | AtModule ModulePath
    | AtImport Int ImportPath
    | AtDeclaration Int DeclarationPath


type ModulePath
    = WholeModule
    | ModuleName
    | ModuleExposingEntry Int ExposingPath


type ImportPath
    = WholeImport
    | ImportedModuleName
    | ImportAliasName
    | ImportExposingEntry Int ExposingPath


type ExposingPath
    = WholeExposingEntry
    | ExposedName


type DeclarationPath
    = WholeDeclaration
    | InFunction FunctionPath
    | AliasName
    | AliasCode
    | AliasDocumentation
    | InAliasAnnotation TypePath
    | ChoiceTypeName
    | ChoiceTypeCode
    | ChoiceTypeDocumentation
    | InChoiceConstructor Int ConstructorPath
    | InPortSignature SignaturePath
    | InfixOperator


type FunctionPath
    = FunctionCode
    | FunctionDocumentation
    | InSignature SignaturePath
    | InImplementation ImplementationPath


type SignaturePath
    = WholeSignature
    | SignatureName
    | SignatureAnnotation TypePath


type ImplementationPath
    = WholeImplementation
    | ImplementationName
    | Parameter Int PatternPath
    | FunctionBody ExprPath


type ConstructorPath
    = WholeConstructor
    | ConstructorName
    | ConstructorArgument Int TypePath


type ExprPath
    = WholeExpression
    | IdentifierPart ReferencePart
    | ApplicationFunction ExprPath
    | ApplicationArgument Int ExprPath
    | OperatorLeft ExprPath
    | OperatorRight ExprPath
    | IfCondition ExprPath
    | IfThen ExprPath
    | IfElse ExprPath
    | Negated ExprPath
    | ListElement Int ExprPath
    | TupleElement Int ExprPath
    | AccessedRecord ExprPath
    | AccessedFieldName
    | FieldAccessorName
    | LambdaParameter Int PatternPath
    | LambdaBody ExprPath
    | CaseSubject ExprPath
    | CaseBranch Int BranchPath
    | LetBinding Int LetBindingPath
    | LetBody ExprPath
    | RecordSetter String Int SetterPath
    | UpdateBaseName
    | UpdatedField String Int SetterPath


type ReferencePart
    = ReferenceName
    | ReferenceQualifier


type LetBindingPath
    = WholeLetBinding
    | InLetSignature SignaturePath
    | InLetImplementation ImplementationPath
    | DestructuringPattern PatternPath
    | DestructuringBody ExprPath


type BranchPath
    = WholeBranch
    | BranchPattern PatternPath
    | BranchBody ExprPath


type SetterPath
    = WholeSetter
    | SetterName
    | SetterValue ExprPath


type PatternPath
    = WholePattern
    | VariableName
    | ConstructorPatternPart ReferencePart
    | PatternArgument Int PatternPath
    | TuplePatternElement Int PatternPath
    | ListPatternElement Int PatternPath
    | ConsHead PatternPath
    | ConsTail PatternPath
    | AliasedPattern PatternPath
    | PatternAliasName
    | RecordPatternField Int


type TypePath
    = WholeAnnotation
    | TypeReferencePart ReferencePart
    | TypeVariableName
    | RecordExtensionName
    | TypeArgument Int TypePath
    | TupleTypeElement Int TypePath
    | ArrowInput TypePath
    | ArrowOutput TypePath
    | RecordField String Int FieldPath
    | ExtensibleRecordField String Int FieldPath


type FieldPath
    = WholeField
    | FieldName
    | FieldType TypePath


{-| Compare the structural addresses, including the node's role and index.
A whole-node address also contains its descendants and selections.
-}
isPrefixOf : FilePath -> FilePath -> Bool
isPrefixOf outer inner =
    case ( outer, inner ) of
        ( WholeFile, _ ) ->
            True

        ( AtModule left, AtModule right ) ->
            modulePrefix left right

        ( AtImport leftIndex left, AtImport rightIndex right ) ->
            leftIndex == rightIndex && importPrefix left right

        ( AtDeclaration leftIndex left, AtDeclaration rightIndex right ) ->
            leftIndex == rightIndex && declarationPrefix left right

        _ ->
            False


modulePrefix : ModulePath -> ModulePath -> Bool
modulePrefix outer inner =
    case ( outer, inner ) of
        ( WholeModule, _ ) ->
            True

        ( ModuleExposingEntry leftIndex left, ModuleExposingEntry rightIndex right ) ->
            leftIndex == rightIndex && exposingPrefix left right

        _ ->
            outer == inner


importPrefix : ImportPath -> ImportPath -> Bool
importPrefix outer inner =
    case ( outer, inner ) of
        ( WholeImport, _ ) ->
            True

        ( ImportExposingEntry leftIndex left, ImportExposingEntry rightIndex right ) ->
            leftIndex == rightIndex && exposingPrefix left right

        _ ->
            outer == inner


exposingPrefix : ExposingPath -> ExposingPath -> Bool
exposingPrefix outer inner =
    outer == WholeExposingEntry || outer == inner


declarationPrefix : DeclarationPath -> DeclarationPath -> Bool
declarationPrefix outer inner =
    case ( outer, inner ) of
        ( WholeDeclaration, _ ) ->
            True

        ( InFunction left, InFunction right ) ->
            functionPrefix left right

        ( InAliasAnnotation left, InAliasAnnotation right ) ->
            typePrefix left right

        ( InChoiceConstructor leftIndex left, InChoiceConstructor rightIndex right ) ->
            leftIndex == rightIndex && constructorPrefix left right

        ( InPortSignature left, InPortSignature right ) ->
            signaturePrefix left right

        _ ->
            outer == inner


functionPrefix : FunctionPath -> FunctionPath -> Bool
functionPrefix outer inner =
    case ( outer, inner ) of
        ( InSignature left, InSignature right ) ->
            signaturePrefix left right

        ( InImplementation left, InImplementation right ) ->
            implementationPrefix left right

        _ ->
            outer == inner


signaturePrefix : SignaturePath -> SignaturePath -> Bool
signaturePrefix outer inner =
    case ( outer, inner ) of
        ( WholeSignature, _ ) ->
            True

        ( SignatureAnnotation left, SignatureAnnotation right ) ->
            typePrefix left right

        _ ->
            outer == inner


implementationPrefix : ImplementationPath -> ImplementationPath -> Bool
implementationPrefix outer inner =
    case ( outer, inner ) of
        ( WholeImplementation, _ ) ->
            True

        ( Parameter leftIndex left, Parameter rightIndex right ) ->
            leftIndex == rightIndex && patternPrefix left right

        ( FunctionBody left, FunctionBody right ) ->
            expressionPrefix left right

        _ ->
            outer == inner


constructorPrefix : ConstructorPath -> ConstructorPath -> Bool
constructorPrefix outer inner =
    case ( outer, inner ) of
        ( WholeConstructor, _ ) ->
            True

        ( ConstructorArgument leftIndex left, ConstructorArgument rightIndex right ) ->
            leftIndex == rightIndex && typePrefix left right

        _ ->
            outer == inner


expressionPrefix : ExprPath -> ExprPath -> Bool
expressionPrefix outer inner =
    case ( outer, inner ) of
        ( WholeExpression, _ ) ->
            True

        ( ApplicationFunction left, ApplicationFunction right ) ->
            expressionPrefix left right

        ( ApplicationArgument leftIndex left, ApplicationArgument rightIndex right ) ->
            leftIndex == rightIndex && expressionPrefix left right

        ( OperatorLeft left, OperatorLeft right ) ->
            expressionPrefix left right

        ( OperatorRight left, OperatorRight right ) ->
            expressionPrefix left right

        ( IfCondition left, IfCondition right ) ->
            expressionPrefix left right

        ( IfThen left, IfThen right ) ->
            expressionPrefix left right

        ( IfElse left, IfElse right ) ->
            expressionPrefix left right

        ( Negated left, Negated right ) ->
            expressionPrefix left right

        ( ListElement leftIndex left, ListElement rightIndex right ) ->
            leftIndex == rightIndex && expressionPrefix left right

        ( TupleElement leftIndex left, TupleElement rightIndex right ) ->
            leftIndex == rightIndex && expressionPrefix left right

        ( AccessedRecord left, AccessedRecord right ) ->
            expressionPrefix left right

        ( LambdaParameter leftIndex left, LambdaParameter rightIndex right ) ->
            leftIndex == rightIndex && patternPrefix left right

        ( LambdaBody left, LambdaBody right ) ->
            expressionPrefix left right

        ( CaseSubject left, CaseSubject right ) ->
            expressionPrefix left right

        ( CaseBranch leftIndex left, CaseBranch rightIndex right ) ->
            leftIndex == rightIndex && branchPrefix left right

        ( LetBinding leftIndex left, LetBinding rightIndex right ) ->
            leftIndex == rightIndex && letBindingPrefix left right

        ( LetBody left, LetBody right ) ->
            expressionPrefix left right

        ( RecordSetter leftName leftIndex left, RecordSetter rightName rightIndex right ) ->
            leftName == rightName && leftIndex == rightIndex && setterPrefix left right

        ( UpdatedField leftName leftIndex left, UpdatedField rightName rightIndex right ) ->
            leftName == rightName && leftIndex == rightIndex && setterPrefix left right

        _ ->
            outer == inner


letBindingPrefix : LetBindingPath -> LetBindingPath -> Bool
letBindingPrefix outer inner =
    case ( outer, inner ) of
        ( WholeLetBinding, _ ) ->
            True

        ( InLetSignature left, InLetSignature right ) ->
            signaturePrefix left right

        ( InLetImplementation left, InLetImplementation right ) ->
            implementationPrefix left right

        ( DestructuringPattern left, DestructuringPattern right ) ->
            patternPrefix left right

        ( DestructuringBody left, DestructuringBody right ) ->
            expressionPrefix left right

        _ ->
            outer == inner


branchPrefix : BranchPath -> BranchPath -> Bool
branchPrefix outer inner =
    case ( outer, inner ) of
        ( WholeBranch, _ ) ->
            True

        ( BranchPattern left, BranchPattern right ) ->
            patternPrefix left right

        ( BranchBody left, BranchBody right ) ->
            expressionPrefix left right

        _ ->
            False


setterPrefix : SetterPath -> SetterPath -> Bool
setterPrefix outer inner =
    case ( outer, inner ) of
        ( WholeSetter, _ ) ->
            True

        ( SetterValue left, SetterValue right ) ->
            expressionPrefix left right

        _ ->
            outer == inner


patternPrefix : PatternPath -> PatternPath -> Bool
patternPrefix outer inner =
    case ( outer, inner ) of
        ( WholePattern, _ ) ->
            True

        ( PatternArgument leftIndex left, PatternArgument rightIndex right ) ->
            leftIndex == rightIndex && patternPrefix left right

        ( TuplePatternElement leftIndex left, TuplePatternElement rightIndex right ) ->
            leftIndex == rightIndex && patternPrefix left right

        ( ListPatternElement leftIndex left, ListPatternElement rightIndex right ) ->
            leftIndex == rightIndex && patternPrefix left right

        ( ConsHead left, ConsHead right ) ->
            patternPrefix left right

        ( ConsTail left, ConsTail right ) ->
            patternPrefix left right

        ( AliasedPattern left, AliasedPattern right ) ->
            patternPrefix left right

        _ ->
            outer == inner


typePrefix : TypePath -> TypePath -> Bool
typePrefix outer inner =
    case ( outer, inner ) of
        ( WholeAnnotation, _ ) ->
            True

        ( TypeArgument leftIndex left, TypeArgument rightIndex right ) ->
            leftIndex == rightIndex && typePrefix left right

        ( TupleTypeElement leftIndex left, TupleTypeElement rightIndex right ) ->
            leftIndex == rightIndex && typePrefix left right

        ( ArrowInput left, ArrowInput right ) ->
            typePrefix left right

        ( ArrowOutput left, ArrowOutput right ) ->
            typePrefix left right

        ( RecordField leftName leftIndex left, RecordField rightName rightIndex right ) ->
            leftName == rightName && leftIndex == rightIndex && fieldPrefix left right

        ( ExtensibleRecordField leftName leftIndex left, ExtensibleRecordField rightName rightIndex right ) ->
            leftName == rightName && leftIndex == rightIndex && fieldPrefix left right

        _ ->
            outer == inner


fieldPrefix : FieldPath -> FieldPath -> Bool
fieldPrefix outer inner =
    case ( outer, inner ) of
        ( WholeField, _ ) ->
            True

        ( FieldType left, FieldType right ) ->
            typePrefix left right

        _ ->
            outer == inner
