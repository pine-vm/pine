module ElmSyntax.Concrete.SourceLookup exposing
    ( documentationRanges
    , nameRangeAtNodePath
    , pathAtLocation
    , qualifierRangeAtNodePath
    , rangeAtPath
    )

{-| Project structural addresses onto concrete syntax and find an address at a
cursor location. Concrete parentheses are transparent in both directions.
-}

import Dict exposing (Dict)
import ElmSyntax.Concrete.Declaration as Declaration exposing (Declaration)
import ElmSyntax.Concrete.Exposing as Exposing exposing (Exposing, TopLevelExpose)
import ElmSyntax.Concrete.Expression as Expression exposing (Expression)
import ElmSyntax.Concrete.File as File
import ElmSyntax.Concrete.Import as Import
import ElmSyntax.Concrete.Module as Module exposing (Module)
import ElmSyntax.Concrete.Node as Node exposing (Node(..))
import ElmSyntax.Concrete.Pattern as Pattern exposing (Pattern)
import ElmSyntax.Concrete.Range as Range exposing (Location, Range)
import ElmSyntax.Concrete.SeparatedSyntaxList as SeparatedSyntaxList exposing (SeparatedSyntaxList)
import ElmSyntax.Concrete.TypeAnnotation as TypeAnnotation exposing (TypeAnnotation)
import ElmSyntax.Path exposing (BranchPath(..), ConstructorPath(..), DeclarationPath(..), ExposingPath(..), ExprPath(..), FieldPath(..), FilePath(..), FunctionPath(..), ImplementationPath(..), ImportPath(..), LetBindingPath(..), ModulePath(..), PatternPath(..), ReferencePart(..), SetterPath(..), SignaturePath(..), TypePath(..))


type RangeProjection
    = ExactRange
    | NodePart ReferencePart


rangeAtPath : FilePath -> File.File -> Maybe Range
rangeAtPath path file =
    rangeAtPathWith ExactRange path file


{-| Resolve the name of a whole-node address without building another path.
-}
nameRangeAtNodePath : FilePath -> File.File -> Maybe Range
nameRangeAtNodePath path file =
    rangeAtPathWith (NodePart ReferenceName) path file


{-| Resolve the qualifier of a whole-node address, excluding the trailing dot.
-}
qualifierRangeAtNodePath : FilePath -> File.File -> Maybe Range
qualifierRangeAtNodePath path file =
    rangeAtPathWith (NodePart ReferenceQualifier) path file


rangeAtPathWith : RangeProjection -> FilePath -> File.File -> Maybe Range
rangeAtPathWith projection path file =
    case path of
        WholeFile ->
            case projection of
                ExactRange ->
                    Just
                        (Range.combine
                            (Node.range file.moduleDefinition
                                :: (List.map Node.range file.imports
                                        ++ List.map Node.range file.declarations
                                        ++ List.map Node.range file.comments
                                        ++ List.map Node.range file.incompleteDeclarations
                                   )
                            )
                        )

                NodePart _ ->
                    Nothing

        AtModule child ->
            moduleRange projection child file.moduleDefinition

        AtImport index child ->
            case listItemAt index file.imports of
                Just imported ->
                    importRange projection child imported

                Nothing ->
                    Nothing

        AtDeclaration index child ->
            case listItemAt index file.declarations of
                Just declaration ->
                    declarationRange projection child declaration

                Nothing ->
                    Nothing


moduleRange : RangeProjection -> ModulePath -> Node Module -> Maybe Range
moduleRange projection path (Node range moduleValue) =
    case path of
        WholeModule ->
            namedNodeRange projection range (moduleNameRange moduleValue)

        ModuleName ->
            exactRangeOnly projection (Just (moduleNameRange moduleValue))

        ModuleExposingEntry index child ->
            exposingEntryRange projection index child (moduleExposingEntries moduleValue)


importRange : RangeProjection -> ImportPath -> Node Import.Import -> Maybe Range
importRange projection path (Node range imported) =
    case path of
        WholeImport ->
            namedNodeRange projection range (Node.range imported.moduleName)

        ImportedModuleName ->
            exactRangeOnly projection (Just (Node.range imported.moduleName))

        ImportAliasName ->
            case imported.moduleAlias of
                Just ( _, Node aliasRange _ ) ->
                    exactRangeOnly projection (Just aliasRange)

                Nothing ->
                    Nothing

        ImportExposingEntry index child ->
            case imported.exposingList of
                Just ( _, Node _ clause ) ->
                    exposingEntryRange projection index child (exposingEntries clause)

                Nothing ->
                    Nothing


exposingEntryRange : RangeProjection -> Int -> ExposingPath -> List (Node TopLevelExpose) -> Maybe Range
exposingEntryRange projection index path entries =
    case listItemAt index entries of
        Just (Node range exposed) ->
            case path of
                WholeExposingEntry ->
                    case projection of
                        ExactRange ->
                            Just range

                        NodePart ReferenceName ->
                            Just (exposedNameRange range exposed)

                        NodePart ReferenceQualifier ->
                            Nothing

                ExposedName ->
                    exactRangeOnly projection (Just (exposedNameRange range exposed))

        Nothing ->
            Nothing


exposedNameRange : Range -> TopLevelExpose -> Range
exposedNameRange range exposed =
    case exposed of
        Exposing.InfixExpose operator ->
            Node.range operator

        Exposing.FunctionExpose name ->
            rangeAtStart range (String.length name)

        Exposing.TypeOrAliasExpose name ->
            rangeAtStart range (String.length name)

        Exposing.TypeExpose exposedType ->
            rangeAtStart range (String.length exposedType.name)


declarationRange : RangeProjection -> DeclarationPath -> Node Declaration -> Maybe Range
declarationRange projection path (Node range declaration) =
    case path of
        WholeDeclaration ->
            case projection of
                ExactRange ->
                    Just range

                NodePart ReferenceName ->
                    Just (declarationNameRange declaration)

                NodePart ReferenceQualifier ->
                    Nothing

        InFunction functionPath ->
            case declaration of
                Declaration.FunctionDeclaration function ->
                    case functionPath of
                        FunctionCode ->
                            exactRangeOnly projection (Just (codeRange range function.documentation))

                        FunctionDocumentation ->
                            exactRangeOnly projection (Maybe.map Node.range function.documentation)

                        InSignature child ->
                            optionalSignatureRange projection child function.signature

                        InImplementation child ->
                            implementationRange projection child function.declaration

                _ ->
                    Nothing

        AliasName ->
            case declaration of
                Declaration.AliasDeclaration alias ->
                    exactRangeOnly projection (Just (Node.range alias.name))

                _ ->
                    Nothing

        AliasCode ->
            case declaration of
                Declaration.AliasDeclaration alias ->
                    exactRangeOnly projection (Just (codeRange range alias.documentation))

                _ ->
                    Nothing

        AliasDocumentation ->
            case declaration of
                Declaration.AliasDeclaration alias ->
                    exactRangeOnly projection (Maybe.map Node.range alias.documentation)

                _ ->
                    Nothing

        InAliasAnnotation child ->
            case declaration of
                Declaration.AliasDeclaration alias ->
                    typeRange projection child alias.typeAnnotation

                _ ->
                    Nothing

        ChoiceTypeName ->
            case declaration of
                Declaration.ChoiceTypeDeclaration choice ->
                    exactRangeOnly projection (Just (Node.range choice.name))

                _ ->
                    Nothing

        ChoiceTypeCode ->
            case declaration of
                Declaration.ChoiceTypeDeclaration choice ->
                    exactRangeOnly projection (Just (codeRange range choice.documentation))

                _ ->
                    Nothing

        ChoiceTypeDocumentation ->
            case declaration of
                Declaration.ChoiceTypeDeclaration choice ->
                    exactRangeOnly projection (Maybe.map Node.range choice.documentation)

                _ ->
                    Nothing

        InChoiceConstructor index child ->
            case declaration of
                Declaration.ChoiceTypeDeclaration choice ->
                    case listItemAt index (separatedToList choice.constructors) of
                        Just constructor ->
                            constructorRange projection child constructor

                        Nothing ->
                            Nothing

                _ ->
                    Nothing

        InPortSignature child ->
            case declaration of
                Declaration.PortDeclaration _ signature ->
                    signatureRange projection child signature

                _ ->
                    Nothing

        InfixOperator ->
            case declaration of
                Declaration.InfixDeclaration infix ->
                    exactRangeOnly projection (Just (Node.range infix.operator))

                _ ->
                    Nothing


declarationNameRange : Declaration -> Range
declarationNameRange declaration =
    case declaration of
        Declaration.FunctionDeclaration function ->
            Node.range (Node.value function.declaration).name

        Declaration.AliasDeclaration alias ->
            Node.range alias.name

        Declaration.ChoiceTypeDeclaration choice ->
            Node.range choice.name

        Declaration.PortDeclaration _ signature ->
            Node.range signature.name

        Declaration.InfixDeclaration infix ->
            Node.range infix.operator


codeRange : Range -> Maybe (Node String) -> Range
codeRange range documentation =
    case documentation of
        Just (Node commentRange _) ->
            { start = { row = commentRange.end.row + 1, column = 1 }
            , end = range.end
            }

        Nothing ->
            { start = { row = range.start.row, column = 1 }
            , end = range.end
            }


documentationRanges : File.File -> List Range
documentationRanges file =
    List.filterMap (Node.value >> documentationRange) file.declarations


documentationRange : Declaration -> Maybe Range
documentationRange declaration =
    case declaration of
        Declaration.FunctionDeclaration function ->
            Maybe.map Node.range function.documentation

        Declaration.AliasDeclaration alias ->
            Maybe.map Node.range alias.documentation

        Declaration.ChoiceTypeDeclaration choice ->
            Maybe.map Node.range choice.documentation

        Declaration.PortDeclaration _ _ ->
            Nothing

        Declaration.InfixDeclaration _ ->
            Nothing


signatureRange : RangeProjection -> SignaturePath -> Expression.Signature -> Maybe Range
signatureRange projection path signature =
    case path of
        WholeSignature ->
            case projection of
                ExactRange ->
                    Just (wholeSignatureRange signature)

                NodePart part ->
                    unqualifiedRange part (Node.range signature.name)

        SignatureName ->
            exactRangeOnly projection (Just (Node.range signature.name))

        SignatureAnnotation child ->
            typeRange projection child signature.typeAnnotation


optionalSignatureRange : RangeProjection -> SignaturePath -> Maybe (Node Expression.Signature) -> Maybe Range
optionalSignatureRange projection path signature =
    case signature of
        Just (Node _ value) ->
            signatureRange projection path value

        Nothing ->
            Nothing


wholeSignatureRange : Expression.Signature -> Range
wholeSignatureRange signature =
    Range.combine [ Node.range signature.name, Node.range signature.typeAnnotation ]


implementationRange : RangeProjection -> ImplementationPath -> Node Expression.FunctionImplementation -> Maybe Range
implementationRange projection path (Node range implementation) =
    case path of
        WholeImplementation ->
            namedNodeRange projection range (Node.range implementation.name)

        ImplementationName ->
            exactRangeOnly projection (Just (Node.range implementation.name))

        Parameter index child ->
            patternListRange projection index child implementation.arguments

        FunctionBody child ->
            expressionRange projection child implementation.expression


constructorRange : RangeProjection -> ConstructorPath -> Node Declaration.ValueConstructor -> Maybe Range
constructorRange projection path (Node range constructor) =
    case path of
        WholeConstructor ->
            namedNodeRange projection range (Node.range constructor.name)

        ConstructorName ->
            exactRangeOnly projection (Just (Node.range constructor.name))

        ConstructorArgument index child ->
            typeListRange projection index child constructor.arguments


expressionRange : RangeProjection -> ExprPath -> Node Expression -> Maybe Range
expressionRange projection path source =
    case source of
        Node _ (Expression.Parenthesized inner) ->
            expressionRange projection path inner

        Node range expression ->
            case path of
                WholeExpression ->
                    case projection of
                        ExactRange ->
                            Just range

                        NodePart part ->
                            expressionPartRange part range expression

                IdentifierPart part ->
                    case projection of
                        ExactRange ->
                            case expression of
                                Expression.Identifier qualifier name ->
                                    referenceRange part range qualifier name

                                _ ->
                                    Nothing

                        NodePart _ ->
                            Nothing

                ApplicationFunction child ->
                    case expression of
                        Expression.Application function _ ->
                            expressionRange projection child function

                        _ ->
                            Nothing

                ApplicationArgument index child ->
                    case expression of
                        Expression.Application _ arguments ->
                            expressionListRange projection index child arguments

                        _ ->
                            Nothing

                OperatorLeft child ->
                    case expression of
                        Expression.OperatorApplication _ _ left _ ->
                            expressionRange projection child left

                        _ ->
                            Nothing

                OperatorRight child ->
                    case expression of
                        Expression.OperatorApplication _ _ _ right ->
                            expressionRange projection child right

                        _ ->
                            Nothing

                IfCondition child ->
                    case expression of
                        Expression.IfBlock _ condition _ _ _ _ ->
                            expressionRange projection child condition

                        _ ->
                            Nothing

                IfThen child ->
                    case expression of
                        Expression.IfBlock _ _ _ yes _ _ ->
                            expressionRange projection child yes

                        _ ->
                            Nothing

                IfElse child ->
                    case expression of
                        Expression.IfBlock _ _ _ _ _ no ->
                            expressionRange projection child no

                        _ ->
                            Nothing

                Negated child ->
                    case expression of
                        Expression.Negation operand ->
                            expressionRange projection child operand

                        _ ->
                            Nothing

                ListElement index child ->
                    case expression of
                        Expression.ListExpr items ->
                            expressionListRange projection index child (separatedToList items)

                        _ ->
                            Nothing

                TupleElement index child ->
                    case expression of
                        Expression.TupledExpression items ->
                            expressionListRange projection index child (separatedToList items)

                        _ ->
                            Nothing

                AccessedRecord child ->
                    case expression of
                        Expression.RecordAccess record _ ->
                            expressionRange projection child record

                        _ ->
                            Nothing

                AccessedFieldName ->
                    case expression of
                        Expression.RecordAccess _ name ->
                            exactRangeOnly projection (Just (Node.range name))

                        _ ->
                            Nothing

                FieldAccessorName ->
                    case expression of
                        Expression.RecordAccessFunction name ->
                            exactRangeOnly projection (Just (rangeAtEnd range (String.length (String.dropLeft 1 name))))

                        _ ->
                            Nothing

                LambdaParameter index child ->
                    case expression of
                        Expression.LambdaExpression lambda ->
                            patternListRange projection index child lambda.arguments

                        _ ->
                            Nothing

                LambdaBody child ->
                    case expression of
                        Expression.LambdaExpression lambda ->
                            expressionRange projection child lambda.expression

                        _ ->
                            Nothing

                CaseSubject child ->
                    case expression of
                        Expression.CaseExpression block ->
                            expressionRange projection child block.expression

                        _ ->
                            Nothing

                CaseBranch index child ->
                    case expression of
                        Expression.CaseExpression block ->
                            case listItemAt index block.cases of
                                Just branch ->
                                    branchRange projection child branch

                                Nothing ->
                                    Nothing

                        _ ->
                            Nothing

                LetBinding index child ->
                    case expression of
                        Expression.LetExpression block ->
                            case listItemAt index block.declarations of
                                Just binding ->
                                    letBindingRange projection child binding

                                Nothing ->
                                    Nothing

                        _ ->
                            Nothing

                LetBody child ->
                    case expression of
                        Expression.LetExpression block ->
                            expressionRange projection child block.expression

                        _ ->
                            Nothing

                RecordSetter field occurrence child ->
                    case expression of
                        Expression.RecordExpr fields ->
                            namedSetterRange projection field occurrence child fields

                        _ ->
                            Nothing

                UpdateBaseName ->
                    case expression of
                        Expression.RecordUpdateExpression name _ _ ->
                            exactRangeOnly projection (Just (Node.range name))

                        _ ->
                            Nothing

                UpdatedField field occurrence child ->
                    case expression of
                        Expression.RecordUpdateExpression _ _ fields ->
                            namedSetterRange projection field occurrence child fields

                        _ ->
                            Nothing


expressionPartRange : ReferencePart -> Range -> Expression -> Maybe Range
expressionPartRange part range expression =
    case expression of
        Expression.Identifier qualifier name ->
            referenceRange part range qualifier name

        Expression.RecordUpdateExpression name _ _ ->
            unqualifiedRange part (Node.range name)

        Expression.RecordAccess _ name ->
            unqualifiedRange part (Node.range name)

        Expression.RecordAccessFunction name ->
            unqualifiedRange part (rangeAtEnd range (String.length (String.dropLeft 1 name)))

        _ ->
            Nothing


expressionListRange : RangeProjection -> Int -> ExprPath -> List (Node Expression) -> Maybe Range
expressionListRange projection index path items =
    case listItemAt index items of
        Just item ->
            expressionRange projection path item

        Nothing ->
            Nothing


letBindingRange : RangeProjection -> LetBindingPath -> Node Expression.LetDeclaration -> Maybe Range
letBindingRange projection path (Node range binding) =
    case path of
        WholeLetBinding ->
            exactRangeOnly projection (Just range)

        InLetSignature child ->
            case binding of
                Expression.LetFunction function ->
                    optionalSignatureRange projection child function.signature

                _ ->
                    Nothing

        InLetImplementation child ->
            case binding of
                Expression.LetFunction function ->
                    implementationRange projection child function.declaration

                _ ->
                    Nothing

        DestructuringPattern child ->
            case binding of
                Expression.LetDestructuring pattern _ _ ->
                    patternRange projection child pattern

                _ ->
                    Nothing

        DestructuringBody child ->
            case binding of
                Expression.LetDestructuring _ _ value ->
                    expressionRange projection child value

                _ ->
                    Nothing


branchRange : RangeProjection -> BranchPath -> Expression.Case -> Maybe Range
branchRange projection path branch =
    case path of
        WholeBranch ->
            exactRangeOnly projection (Just (wholeBranchRange branch))

        BranchPattern child ->
            patternRange projection child branch.pattern

        BranchBody child ->
            expressionRange projection child branch.expression


wholeBranchRange : Expression.Case -> Range
wholeBranchRange branch =
    Range.combine [ Node.range branch.pattern, Node.range branch.expression ]


setterRange : RangeProjection -> SetterPath -> Expression.RecordExprField -> Maybe Range
setterRange projection path setter =
    case path of
        WholeSetter ->
            case projection of
                ExactRange ->
                    Just (wholeSetterRange setter)

                NodePart part ->
                    unqualifiedRange part (Node.range setter.fieldName)

        SetterName ->
            exactRangeOnly projection (Just (Node.range setter.fieldName))

        SetterValue child ->
            expressionRange projection child setter.valueExpr


namedSetterRange : RangeProjection -> String -> Int -> SetterPath -> SeparatedSyntaxList Expression.RecordExprField -> Maybe Range
namedSetterRange projection name occurrence path fields =
    case namedItemAt setterFieldName name occurrence (separatedToList fields) of
        Just setter ->
            setterRange projection path setter

        Nothing ->
            Nothing


wholeSetterRange : Expression.RecordExprField -> Range
wholeSetterRange setter =
    Range.combine [ Node.range setter.fieldName, Node.range setter.valueExpr ]


setterFieldName : Expression.RecordExprField -> String
setterFieldName setter =
    Node.value setter.fieldName


patternRange : RangeProjection -> PatternPath -> Node Pattern -> Maybe Range
patternRange projection path source =
    case source of
        Node _ (Pattern.ParenthesizedPattern inner) ->
            patternRange projection path inner

        Node range pattern ->
            case path of
                WholePattern ->
                    case projection of
                        ExactRange ->
                            Just range

                        NodePart part ->
                            case pattern of
                                Pattern.VarPattern _ ->
                                    unqualifiedRange part range

                                Pattern.NamedPattern name _ ->
                                    patternReferenceRange part range name.moduleName name.name

                                Pattern.AsPattern _ _ name ->
                                    unqualifiedRange part (Node.range name)

                                _ ->
                                    Nothing

                VariableName ->
                    case pattern of
                        Pattern.VarPattern _ ->
                            exactRangeOnly projection (Just range)

                        _ ->
                            Nothing

                ConstructorPatternPart part ->
                    case projection of
                        ExactRange ->
                            case pattern of
                                Pattern.NamedPattern name _ ->
                                    patternReferenceRange part range name.moduleName name.name

                                _ ->
                                        Nothing

                        NodePart _ ->
                            Nothing

                PatternArgument index child ->
                    case pattern of
                        Pattern.NamedPattern _ arguments ->
                            patternListRange projection index child arguments

                        _ ->
                            Nothing

                TuplePatternElement index child ->
                    case pattern of
                        Pattern.TuplePattern items ->
                            patternListRange projection index child (separatedToList items)

                        _ ->
                            Nothing

                ListPatternElement index child ->
                    case pattern of
                        Pattern.ListPattern items ->
                            patternListRange projection index child (separatedToList items)

                        _ ->
                            Nothing

                ConsHead child ->
                    case pattern of
                        Pattern.UnConsPattern head _ _ ->
                            patternRange projection child head

                        _ ->
                            Nothing

                ConsTail child ->
                    case pattern of
                        Pattern.UnConsPattern _ _ tail ->
                            patternRange projection child tail

                        _ ->
                            Nothing

                AliasedPattern child ->
                    case pattern of
                        Pattern.AsPattern inner _ _ ->
                            patternRange projection child inner

                        _ ->
                            Nothing

                PatternAliasName ->
                    case pattern of
                        Pattern.AsPattern _ _ name ->
                            exactRangeOnly projection (Just (Node.range name))

                        _ ->
                            Nothing

                RecordPatternField index ->
                    case pattern of
                        Pattern.RecordPattern fields ->
                            case listItemAt index (separatedToList fields) of
                                Just (Node nameRange _) ->
                                    exactRangeOnly projection (Just nameRange)

                                Nothing ->
                                    Nothing

                        _ ->
                            Nothing


patternReferenceRange : ReferencePart -> Range -> List String -> String -> Maybe Range
patternReferenceRange part range moduleName name =
    let
        qualifier =
            String.join "." moduleName
    in
    case part of
        ReferenceName ->
            let
                start =
                    if String.isEmpty qualifier then
                        range.start

                    else
                        advanceColumn (String.length qualifier + 1) range.start
            in
            Just (rangeAtStart { range | start = start } (String.length name))

        ReferenceQualifier ->
            if String.isEmpty qualifier then
                Nothing

            else
                Just (rangeAtStart range (String.length qualifier))


patternListRange : RangeProjection -> Int -> PatternPath -> List (Node Pattern) -> Maybe Range
patternListRange projection index path items =
    case listItemAt index items of
        Just item ->
            patternRange projection path item

        Nothing ->
            Nothing


typeRange : RangeProjection -> TypePath -> Node TypeAnnotation -> Maybe Range
typeRange projection path (Node range annotation) =
    case path of
        WholeAnnotation ->
            case projection of
                ExactRange ->
                    Just range

                NodePart part ->
                    case annotation of
                        TypeAnnotation.Typed (Node nameRange ( qualifier, name )) _ ->
                            referenceRange part nameRange qualifier name

                        TypeAnnotation.GenericType name ->
                            unqualifiedRange part (rangeAtStart range (String.length name))

                        TypeAnnotation.GenericRecord name _ _ ->
                            unqualifiedRange part (Node.range name)

                        _ ->
                            Nothing

        TypeReferencePart part ->
            case projection of
                ExactRange ->
                    case annotation of
                        TypeAnnotation.Typed (Node nameRange ( qualifier, name )) _ ->
                            referenceRange part nameRange qualifier name

                        _ ->
                            Nothing

                NodePart _ ->
                    Nothing

        TypeVariableName ->
            case annotation of
                TypeAnnotation.GenericType name ->
                    exactRangeOnly projection (Just (rangeAtStart range (String.length name)))

                _ ->
                    Nothing

        RecordExtensionName ->
            case annotation of
                TypeAnnotation.GenericRecord name _ _ ->
                    exactRangeOnly projection (Just (Node.range name))

                _ ->
                    Nothing

        TypeArgument index child ->
            case annotation of
                TypeAnnotation.Typed _ arguments ->
                    typeListRange projection index child arguments

                _ ->
                    Nothing

        TupleTypeElement index child ->
            case annotation of
                TypeAnnotation.Tupled items ->
                    typeListRange projection index child (separatedToList items)

                _ ->
                    Nothing

        ArrowInput child ->
            case annotation of
                TypeAnnotation.FunctionTypeAnnotation argument _ _ ->
                    typeRange projection child argument

                _ ->
                    Nothing

        ArrowOutput child ->
            case annotation of
                TypeAnnotation.FunctionTypeAnnotation _ _ result ->
                    typeRange projection child result

                _ ->
                    Nothing

        RecordField name occurrence child ->
            case annotation of
                TypeAnnotation.Record fields ->
                    namedTypeFieldRange projection name occurrence child fields

                _ ->
                    Nothing

        ExtensibleRecordField name occurrence child ->
            case annotation of
                TypeAnnotation.GenericRecord _ _ (Node _ fields) ->
                    namedTypeFieldRange projection name occurrence child fields

                _ ->
                    Nothing


typeListRange : RangeProjection -> Int -> TypePath -> List (Node TypeAnnotation) -> Maybe Range
typeListRange projection index path items =
    case listItemAt index items of
        Just item ->
            typeRange projection path item

        Nothing ->
            Nothing


namedTypeFieldRange : RangeProjection -> String -> Int -> FieldPath -> SeparatedSyntaxList (Node TypeAnnotation.RecordField) -> Maybe Range
namedTypeFieldRange projection name occurrence path fields =
    case namedItemAt typeFieldName name occurrence (separatedToList fields) of
        Just field ->
            fieldRange projection path field

        Nothing ->
            Nothing


typeFieldName : Node TypeAnnotation.RecordField -> String
typeFieldName (Node _ field) =
    Node.value field.fieldName


fieldRange : RangeProjection -> FieldPath -> Node TypeAnnotation.RecordField -> Maybe Range
fieldRange projection path (Node range field) =
    case path of
        WholeField ->
            namedNodeRange projection range (Node.range field.fieldName)

        FieldName ->
            exactRangeOnly projection (Just (Node.range field.fieldName))

        FieldType child ->
            typeRange projection child field.fieldType


exactRangeOnly : RangeProjection -> Maybe Range -> Maybe Range
exactRangeOnly projection range =
    case projection of
        ExactRange ->
            range

        NodePart _ ->
            Nothing


namedNodeRange : RangeProjection -> Range -> Range -> Maybe Range
namedNodeRange projection range nameRange =
    case projection of
        ExactRange ->
            Just range

        NodePart part ->
            unqualifiedRange part nameRange


unqualifiedRange : ReferencePart -> Range -> Maybe Range
unqualifiedRange part range =
    case part of
        ReferenceName ->
            Just range

        ReferenceQualifier ->
            Nothing


referenceRange : ReferencePart -> Range -> List String -> String -> Maybe Range
referenceRange part range qualifier name =
    case part of
        ReferenceName ->
            Just (rangeAtEnd range (String.length name))

        ReferenceQualifier ->
            case qualifier of
                [] ->
                    Nothing

                _ :: _ ->
                    Just { range | end = advanceColumn (-(String.length name + 1)) range.end }


rangeAtStart : Range -> Int -> Range
rangeAtStart range width =
    { range | end = advanceColumn width range.start }


rangeAtEnd : Range -> Int -> Range
rangeAtEnd range width =
    { range | start = advanceColumn (-width) range.end }


advanceColumn : Int -> Location -> Location
advanceColumn offset location =
    { row = location.row, column = location.column + offset }


{-| Find the most specific structural node containing the cursor, or the file
root if the cursor is between constructs.
-}
pathAtLocation : Location -> File.File -> FilePath
pathAtLocation location file =
    if contains location (Node.range file.moduleDefinition) then
        AtModule (moduleAt location (Node.value file.moduleDefinition))

    else
        case atIndex location Node.range 0 file.imports of
            Just ( index, Node _ imported ) ->
                AtImport index (importAt location imported)

            Nothing ->
                case atIndex location Node.range 0 file.declarations of
                    Just ( index, Node _ declaration ) ->
                        AtDeclaration index (declarationAt location declaration)

                    Nothing ->
                        WholeFile


moduleAt : Location -> Module -> ModulePath
moduleAt location moduleValue =
    if contains location (moduleNameRange moduleValue) then
        ModuleName

    else
        case atIndex location Node.range 0 (moduleExposingEntries moduleValue) of
            Just ( index, _ ) ->
                ModuleExposingEntry index WholeExposingEntry

            Nothing ->
                WholeModule


importAt : Location -> Import.Import -> ImportPath
importAt location imported =
    if contains location (Node.range imported.moduleName) then
        ImportedModuleName

    else
        case imported.moduleAlias of
            Just ( _, Node aliasRange _ ) ->
                if contains location aliasRange then
                    ImportAliasName

                else
                    importExposingAt location imported.exposingList

            Nothing ->
                importExposingAt location imported.exposingList


importExposingAt : Location -> Maybe ( Location, Node Exposing ) -> ImportPath
importExposingAt location clause =
    case clause of
        Just ( _, Node _ exposed ) ->
            case atIndex location Node.range 0 (exposingEntries exposed) of
                Just ( index, _ ) ->
                    ImportExposingEntry index WholeExposingEntry

                Nothing ->
                    WholeImport

        Nothing ->
            WholeImport


declarationAt : Location -> Declaration -> DeclarationPath
declarationAt location declaration =
    case declaration of
        Declaration.FunctionDeclaration function ->
            case functionChildAt location function of
                Just (SignatureAt signature) ->
                    InFunction (InSignature signature)

                Just (ImplementationAt implementation) ->
                    InFunction (InImplementation implementation)

                Nothing ->
                    WholeDeclaration

        Declaration.AliasDeclaration alias ->
            if contains location (Node.range alias.typeAnnotation) then
                InAliasAnnotation (typeAt location (Node.value alias.typeAnnotation))

            else
                WholeDeclaration

        Declaration.ChoiceTypeDeclaration choice ->
            case atIndex location Node.range 0 (separatedToList choice.constructors) of
                Just ( index, Node _ constructor ) ->
                    InChoiceConstructor index (constructorAt location constructor)

                Nothing ->
                    WholeDeclaration

        Declaration.PortDeclaration _ signature ->
            if contains location (wholeSignatureRange signature) then
                InPortSignature (signatureAt location signature)

            else
                WholeDeclaration

        Declaration.InfixDeclaration _ ->
            WholeDeclaration


type FunctionChild
    = SignatureAt SignaturePath
    | ImplementationAt ImplementationPath


functionChildAt : Location -> Expression.FunctionStruct -> Maybe FunctionChild
functionChildAt location function =
    case function.signature of
        Just (Node _ signature) ->
            if contains location (wholeSignatureRange signature) then
                Just (SignatureAt (signatureAt location signature))

            else
                implementationChildAt location function.declaration

        Nothing ->
            implementationChildAt location function.declaration


signatureAt : Location -> Expression.Signature -> SignaturePath
signatureAt location signature =
    if contains location (Node.range signature.typeAnnotation) then
        SignatureAnnotation (typeAt location (Node.value signature.typeAnnotation))

    else
        WholeSignature


implementationChildAt : Location -> Node Expression.FunctionImplementation -> Maybe FunctionChild
implementationChildAt location (Node range implementation) =
    if contains location range then
        case atIndex location patternNodeRange 0 implementation.arguments of
            Just ( index, parameter ) ->
                Just (ImplementationAt (Parameter index (patternAt location (Node.value parameter))))

            Nothing ->
                if contains location (expressionNodeRange implementation.expression) then
                    Just (ImplementationAt (FunctionBody (expressionAt location (Node.value implementation.expression))))

                else
                    Just (ImplementationAt WholeImplementation)

    else
        Nothing


constructorAt : Location -> Declaration.ValueConstructor -> ConstructorPath
constructorAt location constructor =
    case atIndex location Node.range 0 constructor.arguments of
        Just ( index, argument ) ->
            ConstructorArgument index (typeAt location (Node.value argument))

        Nothing ->
            WholeConstructor


expressionAt : Location -> Expression -> ExprPath
expressionAt location expression =
    case expression of
        Expression.Parenthesized (Node _ inner) ->
            expressionAt location inner

        Expression.Application function arguments ->
            if contains location (expressionNodeRange function) then
                ApplicationFunction (expressionAt location (Node.value function))

            else
                case atIndex location expressionNodeRange 0 arguments of
                    Just ( index, argument ) ->
                        ApplicationArgument index (expressionAt location (Node.value argument))

                    Nothing ->
                        WholeExpression

        Expression.OperatorApplication _ _ left right ->
            if contains location (expressionNodeRange left) then
                OperatorLeft (expressionAt location (Node.value left))

            else if contains location (expressionNodeRange right) then
                OperatorRight (expressionAt location (Node.value right))

            else
                WholeExpression

        Expression.IfBlock _ condition _ yes _ no ->
            if contains location (expressionNodeRange condition) then
                IfCondition (expressionAt location (Node.value condition))

            else if contains location (expressionNodeRange yes) then
                IfThen (expressionAt location (Node.value yes))

            else if contains location (expressionNodeRange no) then
                IfElse (expressionAt location (Node.value no))

            else
                WholeExpression

        Expression.Negation operand ->
            if contains location (expressionNodeRange operand) then
                Negated (expressionAt location (Node.value operand))

            else
                WholeExpression

        Expression.ListExpr items ->
            case atIndex location expressionNodeRange 0 (separatedToList items) of
                Just ( index, item ) ->
                    ListElement index (expressionAt location (Node.value item))

                Nothing ->
                    WholeExpression

        Expression.TupledExpression items ->
            case atIndex location expressionNodeRange 0 (separatedToList items) of
                Just ( index, item ) ->
                    TupleElement index (expressionAt location (Node.value item))

                Nothing ->
                    WholeExpression

        Expression.RecordAccess record _ ->
            if contains location (expressionNodeRange record) then
                AccessedRecord (expressionAt location (Node.value record))

            else
                WholeExpression

        Expression.LambdaExpression lambda ->
            case atIndex location patternNodeRange 0 lambda.arguments of
                Just ( index, parameter ) ->
                    LambdaParameter index (patternAt location (Node.value parameter))

                Nothing ->
                    if contains location (expressionNodeRange lambda.expression) then
                        LambdaBody (expressionAt location (Node.value lambda.expression))

                    else
                        WholeExpression

        Expression.CaseExpression block ->
            if contains location (expressionNodeRange block.expression) then
                CaseSubject (expressionAt location (Node.value block.expression))

            else
                case atIndex location wholeBranchRange 0 block.cases of
                    Just ( index, branch ) ->
                        CaseBranch index (branchAt location branch)

                    Nothing ->
                        WholeExpression

        Expression.LetExpression block ->
            case atIndex location Node.range 0 block.declarations of
                Just ( index, Node _ binding ) ->
                    LetBinding index (letBindingAt location binding)

                Nothing ->
                    if contains location (expressionNodeRange block.expression) then
                        LetBody (expressionAt location (Node.value block.expression))

                    else
                        WholeExpression

        Expression.RecordExpr fields ->
            case settersAt location fields of
                Just ( name, index, setter ) ->
                    RecordSetter name index (setterAt location setter)

                Nothing ->
                    WholeExpression

        Expression.RecordUpdateExpression _ _ fields ->
            case settersAt location fields of
                Just ( name, index, setter ) ->
                    UpdatedField name index (setterAt location setter)

                Nothing ->
                    WholeExpression

        _ ->
            WholeExpression


expressionNodeRange : Node Expression -> Range
expressionNodeRange (Node range expression) =
    case expression of
        Expression.Parenthesized inner ->
            expressionNodeRange inner

        _ ->
            range


patternNodeRange : Node Pattern -> Range
patternNodeRange (Node range pattern) =
    case pattern of
        Pattern.ParenthesizedPattern inner ->
            patternNodeRange inner

        _ ->
            range


settersAt : Location -> SeparatedSyntaxList Expression.RecordExprField -> Maybe ( String, Int, Expression.RecordExprField )
settersAt location fields =
    atNamedItem location setterFieldName wholeSetterRange Dict.empty (separatedToList fields)


setterAt : Location -> Expression.RecordExprField -> SetterPath
setterAt location setter =
    if contains location (expressionNodeRange setter.valueExpr) then
        SetterValue (expressionAt location (Node.value setter.valueExpr))

    else
        WholeSetter


letBindingAt : Location -> Expression.LetDeclaration -> LetBindingPath
letBindingAt location binding =
    case binding of
        Expression.LetFunction function ->
            case functionChildAt location function of
                Just (SignatureAt signature) ->
                    InLetSignature signature

                Just (ImplementationAt implementation) ->
                    InLetImplementation implementation

                Nothing ->
                    WholeLetBinding

        Expression.LetDestructuring pattern _ value ->
            if contains location (patternNodeRange pattern) then
                DestructuringPattern (patternAt location (Node.value pattern))

            else if contains location (expressionNodeRange value) then
                DestructuringBody (expressionAt location (Node.value value))

            else
                WholeLetBinding


branchAt : Location -> Expression.Case -> BranchPath
branchAt location branch =
    if contains location (patternNodeRange branch.pattern) then
        BranchPattern (patternAt location (Node.value branch.pattern))

    else if contains location (expressionNodeRange branch.expression) then
        BranchBody (expressionAt location (Node.value branch.expression))

    else
        WholeBranch


patternAt : Location -> Pattern -> PatternPath
patternAt location pattern =
    case pattern of
        Pattern.ParenthesizedPattern (Node _ inner) ->
            patternAt location inner

        Pattern.NamedPattern _ arguments ->
            case atIndex location patternNodeRange 0 arguments of
                Just ( index, argument ) ->
                    PatternArgument index (patternAt location (Node.value argument))

                Nothing ->
                    WholePattern

        Pattern.TuplePattern items ->
            case atIndex location patternNodeRange 0 (separatedToList items) of
                Just ( index, item ) ->
                    TuplePatternElement index (patternAt location (Node.value item))

                Nothing ->
                    WholePattern

        Pattern.ListPattern items ->
            case atIndex location patternNodeRange 0 (separatedToList items) of
                Just ( index, item ) ->
                    ListPatternElement index (patternAt location (Node.value item))

                Nothing ->
                    WholePattern

        Pattern.UnConsPattern head _ tail ->
            if contains location (patternNodeRange head) then
                ConsHead (patternAt location (Node.value head))

            else if contains location (patternNodeRange tail) then
                ConsTail (patternAt location (Node.value tail))

            else
                WholePattern

        Pattern.AsPattern inner _ _ ->
            if contains location (patternNodeRange inner) then
                AliasedPattern (patternAt location (Node.value inner))

            else
                WholePattern

        Pattern.RecordPattern fields ->
            case atIndex location Node.range 0 (separatedToList fields) of
                Just ( index, _ ) ->
                    RecordPatternField index

                Nothing ->
                    WholePattern

        _ ->
            WholePattern


typeAt : Location -> TypeAnnotation -> TypePath
typeAt location annotation =
    case annotation of
        TypeAnnotation.Typed _ arguments ->
            case atIndex location Node.range 0 arguments of
                Just ( index, argument ) ->
                    TypeArgument index (typeAt location (Node.value argument))

                Nothing ->
                    WholeAnnotation

        TypeAnnotation.Tupled items ->
            case atIndex location Node.range 0 (separatedToList items) of
                Just ( index, item ) ->
                    TupleTypeElement index (typeAt location (Node.value item))

                Nothing ->
                    WholeAnnotation

        TypeAnnotation.FunctionTypeAnnotation argument _ result ->
            if contains location (Node.range argument) then
                ArrowInput (typeAt location (Node.value argument))

            else if contains location (Node.range result) then
                ArrowOutput (typeAt location (Node.value result))

            else
                WholeAnnotation

        TypeAnnotation.Record fields ->
            case fieldsAt location fields of
                Just ( name, index, Node _ field ) ->
                    RecordField name index (fieldAt location field)

                Nothing ->
                    WholeAnnotation

        TypeAnnotation.GenericRecord _ _ (Node _ fields) ->
            case fieldsAt location fields of
                Just ( name, index, Node _ field ) ->
                    ExtensibleRecordField name index (fieldAt location field)

                Nothing ->
                    WholeAnnotation

        TypeAnnotation.GenericType _ ->
            WholeAnnotation

        TypeAnnotation.Unit ->
            WholeAnnotation


fieldsAt : Location -> SeparatedSyntaxList (Node TypeAnnotation.RecordField) -> Maybe ( String, Int, Node TypeAnnotation.RecordField )
fieldsAt location fields =
    atNamedItem location typeFieldName Node.range Dict.empty (separatedToList fields)


fieldAt : Location -> TypeAnnotation.RecordField -> FieldPath
fieldAt location field =
    if contains location (Node.range field.fieldType) then
        FieldType (typeAt location (Node.value field.fieldType))

    else
        WholeField


contains : Location -> Range -> Bool
contains location range =
    case Range.compareLocations range.start location of
        GT ->
            False

        _ ->
            case Range.compareLocations location range.end of
                GT ->
                    False

                _ ->
                    True


atIndex : Location -> (a -> Range) -> Int -> List a -> Maybe ( Int, a )
atIndex location getRange index items =
    case items of
        item :: rest ->
            if contains location (getRange item) then
                Just ( index, item )

            else
                atIndex location getRange (index + 1) rest

        [] ->
            Nothing


atNamedItem : Location -> (a -> String) -> (a -> Range) -> Dict String Int -> List a -> Maybe ( String, Int, a )
atNamedItem location getName getRange seen items =
    case items of
        item :: rest ->
            let
                name =
                    getName item

                occurrence =
                    Maybe.withDefault 0 (Dict.get name seen)
            in
            if contains location (getRange item) then
                Just ( name, occurrence, item )

            else
                atNamedItem location getName getRange (Dict.insert name (occurrence + 1) seen) rest

        [] ->
            Nothing


listItemAt : Int -> List a -> Maybe a
listItemAt index items =
    if index < 0 then
        Nothing

    else
        case items of
            first :: rest ->
                if index == 0 then
                    Just first

                else
                    listItemAt (index - 1) rest

            [] ->
                Nothing


namedItemAt : (a -> String) -> String -> Int -> List a -> Maybe a
namedItemAt getName name occurrence items =
    if occurrence < 0 then
        Nothing

    else
        case items of
            item :: rest ->
                if getName item /= name then
                    namedItemAt getName name occurrence rest

                else if occurrence == 0 then
                    Just item

                else
                    namedItemAt getName name (occurrence - 1) rest

            [] ->
                Nothing


separatedToList : SeparatedSyntaxList a -> List a
separatedToList separated =
    case separated of
        SeparatedSyntaxList.Empty ->
            []

        SeparatedSyntaxList.NonEmpty first rest ->
            first :: List.map Tuple.second rest


moduleExposingEntries : Module -> List (Node TopLevelExpose)
moduleExposingEntries moduleValue =
    case moduleValue of
        Module.NormalModule data ->
            exposingEntries (Node.value data.exposingList)

        Module.PortModule data ->
            exposingEntries (Node.value data.exposingList)

        Module.EffectModule data ->
            exposingEntries (Node.value data.exposingList)


moduleNameRange : Module -> Range
moduleNameRange moduleValue =
    case moduleValue of
        Module.NormalModule data ->
            Node.range data.moduleName

        Module.PortModule data ->
            Node.range data.moduleName

        Module.EffectModule data ->
            Node.range data.moduleName


exposingEntries : Exposing -> List (Node TopLevelExpose)
exposingEntries exposingValue =
    case exposingValue of
        Exposing.All _ ->
            []

        Exposing.Explicit _ entries _ ->
            separatedToList entries
