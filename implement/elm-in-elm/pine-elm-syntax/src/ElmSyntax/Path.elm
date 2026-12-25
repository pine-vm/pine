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
    case outer of
        WholeFile ->
            True

        AtModule left ->
            case inner of
                AtModule right ->
                    modulePrefix left right

                _ ->
                    False

        AtImport leftIndex left ->
            case inner of
                AtImport rightIndex right ->
                    leftIndex == rightIndex && importPrefix left right

                _ ->
                    False

        AtDeclaration leftIndex left ->
            case inner of
                AtDeclaration rightIndex right ->
                    leftIndex == rightIndex && declarationPrefix left right

                _ ->
                    False


modulePrefix : ModulePath -> ModulePath -> Bool
modulePrefix outer inner =
    case outer of
        WholeModule ->
            True

        ModuleName ->
            outer == inner

        ModuleExposingEntry leftIndex left ->
            case inner of
                ModuleExposingEntry rightIndex right ->
                    leftIndex == rightIndex && exposingPrefix left right

                _ ->
                    False


importPrefix : ImportPath -> ImportPath -> Bool
importPrefix outer inner =
    case outer of
        WholeImport ->
            True

        ImportedModuleName ->
            outer == inner

        ImportAliasName ->
            outer == inner

        ImportExposingEntry leftIndex left ->
            case inner of
                ImportExposingEntry rightIndex right ->
                    leftIndex == rightIndex && exposingPrefix left right

                _ ->
                    False


exposingPrefix : ExposingPath -> ExposingPath -> Bool
exposingPrefix outer inner =
    case outer of
        WholeExposingEntry ->
            True

        ExposedName ->
            inner == ExposedName


declarationPrefix : DeclarationPath -> DeclarationPath -> Bool
declarationPrefix outer inner =
    case outer of
        WholeDeclaration ->
            True

        InFunction left ->
            case inner of
                InFunction right ->
                    functionPrefix left right

                _ ->
                    False

        AliasName ->
            outer == inner

        AliasCode ->
            outer == inner

        AliasDocumentation ->
            outer == inner

        InAliasAnnotation left ->
            case inner of
                InAliasAnnotation right ->
                    typePrefix left right

                _ ->
                    False

        ChoiceTypeName ->
            outer == inner

        ChoiceTypeCode ->
            outer == inner

        ChoiceTypeDocumentation ->
            outer == inner

        InChoiceConstructor leftIndex left ->
            case inner of
                InChoiceConstructor rightIndex right ->
                    leftIndex == rightIndex && constructorPrefix left right

                _ ->
                    False

        InPortSignature left ->
            case inner of
                InPortSignature right ->
                    signaturePrefix left right

                _ ->
                    False

        InfixOperator ->
            outer == inner


functionPrefix : FunctionPath -> FunctionPath -> Bool
functionPrefix outer inner =
    case outer of
        FunctionCode ->
            outer == inner

        FunctionDocumentation ->
            outer == inner

        InSignature left ->
            case inner of
                InSignature right ->
                    signaturePrefix left right

                _ ->
                    False

        InImplementation left ->
            case inner of
                InImplementation right ->
                    implementationPrefix left right

                _ ->
                    False


signaturePrefix : SignaturePath -> SignaturePath -> Bool
signaturePrefix outer inner =
    case outer of
        WholeSignature ->
            True

        SignatureName ->
            outer == inner

        SignatureAnnotation left ->
            case inner of
                SignatureAnnotation right ->
                    typePrefix left right

                _ ->
                    False


implementationPrefix : ImplementationPath -> ImplementationPath -> Bool
implementationPrefix outer inner =
    case outer of
        WholeImplementation ->
            True

        ImplementationName ->
            outer == inner

        Parameter leftIndex left ->
            case inner of
                Parameter rightIndex right ->
                    leftIndex == rightIndex && patternPrefix left right

                _ ->
                    False

        FunctionBody left ->
            case inner of
                FunctionBody right ->
                    expressionPrefix left right

                _ ->
                    False


constructorPrefix : ConstructorPath -> ConstructorPath -> Bool
constructorPrefix outer inner =
    case outer of
        WholeConstructor ->
            True

        ConstructorName ->
            outer == inner

        ConstructorArgument leftIndex left ->
            case inner of
                ConstructorArgument rightIndex right ->
                    leftIndex == rightIndex && typePrefix left right

                _ ->
                    False


expressionPrefix : ExprPath -> ExprPath -> Bool
expressionPrefix outer inner =
    case outer of
        WholeExpression ->
            True

        IdentifierPart _ ->
            outer == inner

        ApplicationFunction left ->
            case inner of
                ApplicationFunction right ->
                    expressionPrefix left right

                _ ->
                    False

        ApplicationArgument leftIndex left ->
            case inner of
                ApplicationArgument rightIndex right ->
                    leftIndex == rightIndex && expressionPrefix left right

                _ ->
                    False

        OperatorLeft left ->
            case inner of
                OperatorLeft right ->
                    expressionPrefix left right

                _ ->
                    False

        OperatorRight left ->
            case inner of
                OperatorRight right ->
                    expressionPrefix left right

                _ ->
                    False

        IfCondition left ->
            case inner of
                IfCondition right ->
                    expressionPrefix left right

                _ ->
                    False

        IfThen left ->
            case inner of
                IfThen right ->
                    expressionPrefix left right

                _ ->
                    False

        IfElse left ->
            case inner of
                IfElse right ->
                    expressionPrefix left right

                _ ->
                    False

        Negated left ->
            case inner of
                Negated right ->
                    expressionPrefix left right

                _ ->
                    False

        ListElement leftIndex left ->
            case inner of
                ListElement rightIndex right ->
                    leftIndex == rightIndex && expressionPrefix left right

                _ ->
                    False

        TupleElement leftIndex left ->
            case inner of
                TupleElement rightIndex right ->
                    leftIndex == rightIndex && expressionPrefix left right

                _ ->
                    False

        AccessedRecord left ->
            case inner of
                AccessedRecord right ->
                    expressionPrefix left right

                _ ->
                    False

        AccessedFieldName ->
            outer == inner

        FieldAccessorName ->
            outer == inner

        LambdaParameter leftIndex left ->
            case inner of
                LambdaParameter rightIndex right ->
                    leftIndex == rightIndex && patternPrefix left right

                _ ->
                    False

        LambdaBody left ->
            case inner of
                LambdaBody right ->
                    expressionPrefix left right

                _ ->
                    False

        CaseSubject left ->
            case inner of
                CaseSubject right ->
                    expressionPrefix left right

                _ ->
                    False

        CaseBranch leftIndex left ->
            case inner of
                CaseBranch rightIndex right ->
                    leftIndex == rightIndex && branchPrefix left right

                _ ->
                    False

        LetBinding leftIndex left ->
            case inner of
                LetBinding rightIndex right ->
                    leftIndex == rightIndex && letBindingPrefix left right

                _ ->
                    False

        LetBody left ->
            case inner of
                LetBody right ->
                    expressionPrefix left right

                _ ->
                    False

        RecordSetter leftName leftIndex left ->
            case inner of
                RecordSetter rightName rightIndex right ->
                    leftName == rightName && leftIndex == rightIndex && setterPrefix left right

                _ ->
                    False

        UpdateBaseName ->
            outer == inner

        UpdatedField leftName leftIndex left ->
            case inner of
                UpdatedField rightName rightIndex right ->
                    leftName == rightName && leftIndex == rightIndex && setterPrefix left right

                _ ->
                    False


letBindingPrefix : LetBindingPath -> LetBindingPath -> Bool
letBindingPrefix outer inner =
    case outer of
        WholeLetBinding ->
            True

        InLetSignature left ->
            case inner of
                InLetSignature right ->
                    signaturePrefix left right

                _ ->
                    False

        InLetImplementation left ->
            case inner of
                InLetImplementation right ->
                    implementationPrefix left right

                _ ->
                    False

        DestructuringPattern left ->
            case inner of
                DestructuringPattern right ->
                    patternPrefix left right

                _ ->
                    False

        DestructuringBody left ->
            case inner of
                DestructuringBody right ->
                    expressionPrefix left right

                _ ->
                    False


branchPrefix : BranchPath -> BranchPath -> Bool
branchPrefix outer inner =
    case outer of
        WholeBranch ->
            True

        BranchPattern left ->
            case inner of
                BranchPattern right ->
                    patternPrefix left right

                _ ->
                    False

        BranchBody left ->
            case inner of
                BranchBody right ->
                    expressionPrefix left right

                _ ->
                    False


setterPrefix : SetterPath -> SetterPath -> Bool
setterPrefix outer inner =
    case outer of
        WholeSetter ->
            True

        SetterName ->
            outer == inner

        SetterValue left ->
            case inner of
                SetterValue right ->
                    expressionPrefix left right

                _ ->
                    False


patternPrefix : PatternPath -> PatternPath -> Bool
patternPrefix outer inner =
    case outer of
        WholePattern ->
            True

        VariableName ->
            outer == inner

        ConstructorPatternPart _ ->
            outer == inner

        PatternArgument leftIndex left ->
            case inner of
                PatternArgument rightIndex right ->
                    leftIndex == rightIndex && patternPrefix left right

                _ ->
                    False

        TuplePatternElement leftIndex left ->
            case inner of
                TuplePatternElement rightIndex right ->
                    leftIndex == rightIndex && patternPrefix left right

                _ ->
                    False

        ListPatternElement leftIndex left ->
            case inner of
                ListPatternElement rightIndex right ->
                    leftIndex == rightIndex && patternPrefix left right

                _ ->
                    False

        ConsHead left ->
            case inner of
                ConsHead right ->
                    patternPrefix left right

                _ ->
                    False

        ConsTail left ->
            case inner of
                ConsTail right ->
                    patternPrefix left right

                _ ->
                    False

        AliasedPattern left ->
            case inner of
                AliasedPattern right ->
                    patternPrefix left right

                _ ->
                    False

        PatternAliasName ->
            outer == inner

        RecordPatternField _ ->
            outer == inner


typePrefix : TypePath -> TypePath -> Bool
typePrefix outer inner =
    case outer of
        WholeAnnotation ->
            True

        TypeReferencePart _ ->
            outer == inner

        TypeVariableName ->
            outer == inner

        RecordExtensionName ->
            outer == inner

        TypeArgument leftIndex left ->
            case inner of
                TypeArgument rightIndex right ->
                    leftIndex == rightIndex && typePrefix left right

                _ ->
                    False

        TupleTypeElement leftIndex left ->
            case inner of
                TupleTypeElement rightIndex right ->
                    leftIndex == rightIndex && typePrefix left right

                _ ->
                    False

        ArrowInput left ->
            case inner of
                ArrowInput right ->
                    typePrefix left right

                _ ->
                    False

        ArrowOutput left ->
            case inner of
                ArrowOutput right ->
                    typePrefix left right

                _ ->
                    False

        RecordField leftName leftIndex left ->
            case inner of
                RecordField rightName rightIndex right ->
                    leftName == rightName && leftIndex == rightIndex && fieldPrefix left right

                _ ->
                    False

        ExtensibleRecordField leftName leftIndex left ->
            case inner of
                ExtensibleRecordField rightName rightIndex right ->
                    leftName == rightName && leftIndex == rightIndex && fieldPrefix left right

                _ ->
                    False


fieldPrefix : FieldPath -> FieldPath -> Bool
fieldPrefix outer inner =
    case outer of
        WholeField ->
            True

        FieldName ->
            outer == inner

        FieldType left ->
            case inner of
                FieldType right ->
                    typePrefix left right

                _ ->
                    False
