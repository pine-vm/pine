module ElmSyntax.Concrete.SourceLookup exposing (documentationRanges, pathAtLocation, rangeAtPath)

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


rangeAtPath : FilePath -> File.File -> Maybe Range
rangeAtPath path file =
    case path of
        WholeFile ->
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

        AtModule child ->
            moduleRange child file.moduleDefinition

        AtImport index child ->
            case listItemAt index file.imports of
                Just imported ->
                    importRange child imported

                Nothing ->
                    Nothing

        AtDeclaration index child ->
            case listItemAt index file.declarations of
                Just declaration ->
                    declarationRange child declaration

                Nothing ->
                    Nothing


moduleRange : ModulePath -> Node Module -> Maybe Range
moduleRange path (Node range moduleValue) =
    case path of
        WholeModule ->
            Just range

        ModuleName ->
            Just (moduleNameRange moduleValue)

        ModuleExposingEntry index child ->
            exposingEntryRange index child (moduleExposingEntries moduleValue)


importRange : ImportPath -> Node Import.Import -> Maybe Range
importRange path (Node range imported) =
    case path of
        WholeImport ->
            Just range

        ImportedModuleName ->
            Just (Node.range imported.moduleName)

        ImportAliasName ->
            case imported.moduleAlias of
                Just ( _, Node aliasRange _ ) ->
                    Just aliasRange

                Nothing ->
                    Nothing

        ImportExposingEntry index child ->
            case imported.exposingList of
                Just ( _, Node _ clause ) ->
                    exposingEntryRange index child (exposingEntries clause)

                Nothing ->
                    Nothing


exposingEntryRange : Int -> ExposingPath -> List (Node TopLevelExpose) -> Maybe Range
exposingEntryRange index path entries =
    case listItemAt index entries of
        Just (Node range exposed) ->
            case path of
                WholeExposingEntry ->
                    Just range

                ExposedName ->
                    case exposed of
                        Exposing.InfixExpose operator ->
                            Just (rangeAtStart range (String.length operator))

                        Exposing.FunctionExpose name ->
                            Just (rangeAtStart range (String.length name))

                        Exposing.TypeOrAliasExpose name ->
                            Just (rangeAtStart range (String.length name))

                        Exposing.TypeExpose name ->
                            Just (rangeAtStart range (String.length name.name))

        Nothing ->
            Nothing


declarationRange : DeclarationPath -> Node Declaration -> Maybe Range
declarationRange path (Node range declaration) =
    case ( path, declaration ) of
        ( WholeDeclaration, _ ) ->
            Just range

        ( InFunction functionPath, Declaration.FunctionDeclaration function ) ->
            case functionPath of
                FunctionCode ->
                    Just (codeRange range function.documentation)

                FunctionDocumentation ->
                    Maybe.map Node.range function.documentation

                InSignature child ->
                    optionalSignatureRange child function.signature

                InImplementation child ->
                    implementationRange child function.declaration

        ( AliasName, Declaration.AliasDeclaration alias ) ->
            Just (Node.range alias.name)

        ( AliasCode, Declaration.AliasDeclaration alias ) ->
            Just (codeRange range alias.documentation)

        ( AliasDocumentation, Declaration.AliasDeclaration alias ) ->
            Maybe.map Node.range alias.documentation

        ( InAliasAnnotation child, Declaration.AliasDeclaration alias ) ->
            typeRange child alias.typeAnnotation

        ( ChoiceTypeName, Declaration.ChoiceTypeDeclaration choice ) ->
            Just (Node.range choice.name)

        ( ChoiceTypeCode, Declaration.ChoiceTypeDeclaration choice ) ->
            Just (codeRange range choice.documentation)

        ( ChoiceTypeDocumentation, Declaration.ChoiceTypeDeclaration choice ) ->
            Maybe.map Node.range choice.documentation

        ( InChoiceConstructor index child, Declaration.ChoiceTypeDeclaration choice ) ->
            case listItemAt index (separatedToList choice.constructors) of
                Just constructor ->
                    constructorRange child constructor

                Nothing ->
                    Nothing

        ( InPortSignature child, Declaration.PortDeclaration _ signature ) ->
            signatureRange child signature

        ( InfixOperator, Declaration.InfixDeclaration infix ) ->
            Just (Node.range infix.operator)

        _ ->
            Nothing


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


signatureRange : SignaturePath -> Expression.Signature -> Maybe Range
signatureRange path signature =
    case path of
        WholeSignature ->
            Just (wholeSignatureRange signature)

        SignatureName ->
            Just (Node.range signature.name)

        SignatureAnnotation child ->
            typeRange child signature.typeAnnotation


optionalSignatureRange : SignaturePath -> Maybe (Node Expression.Signature) -> Maybe Range
optionalSignatureRange path signature =
    case signature of
        Just (Node _ value) ->
            signatureRange path value

        Nothing ->
            Nothing


wholeSignatureRange : Expression.Signature -> Range
wholeSignatureRange signature =
    Range.combine [ Node.range signature.name, Node.range signature.typeAnnotation ]


implementationRange : ImplementationPath -> Node Expression.FunctionImplementation -> Maybe Range
implementationRange path (Node range implementation) =
    case path of
        WholeImplementation ->
            Just range

        ImplementationName ->
            Just (Node.range implementation.name)

        Parameter index child ->
            patternListRange index child implementation.arguments

        FunctionBody child ->
            expressionRange child implementation.expression


constructorRange : ConstructorPath -> Node Declaration.ValueConstructor -> Maybe Range
constructorRange path (Node range constructor) =
    case path of
        WholeConstructor ->
            Just range

        ConstructorName ->
            Just (Node.range constructor.name)

        ConstructorArgument index child ->
            typeListRange index child constructor.arguments


expressionRange : ExprPath -> Node Expression -> Maybe Range
expressionRange path source =
    case source of
        Node _ (Expression.Parenthesized inner) ->
            expressionRange path inner

        Node range expression ->
            case ( path, expression ) of
                ( WholeExpression, _ ) ->
                    Just range

                ( IdentifierPart part, Expression.Identifier qualifier name ) ->
                    referenceRange part range qualifier name

                ( ApplicationFunction child, Expression.Application function _ ) ->
                    expressionRange child function

                ( ApplicationArgument index child, Expression.Application _ arguments ) ->
                    expressionListRange index child arguments

                ( OperatorLeft child, Expression.OperatorApplication _ _ left _ ) ->
                    expressionRange child left

                ( OperatorRight child, Expression.OperatorApplication _ _ _ right ) ->
                    expressionRange child right

                ( IfCondition child, Expression.IfBlock _ condition _ _ _ _ ) ->
                    expressionRange child condition

                ( IfThen child, Expression.IfBlock _ _ _ yes _ _ ) ->
                    expressionRange child yes

                ( IfElse child, Expression.IfBlock _ _ _ _ _ no ) ->
                    expressionRange child no

                ( Negated child, Expression.Negation operand ) ->
                    expressionRange child operand

                ( ListElement index child, Expression.ListExpr items ) ->
                    expressionListRange index child (separatedToList items)

                ( TupleElement index child, Expression.TupledExpression items ) ->
                    expressionListRange index child (separatedToList items)

                ( AccessedRecord child, Expression.RecordAccess record _ ) ->
                    expressionRange child record

                ( AccessedFieldName, Expression.RecordAccess _ name ) ->
                    Just (Node.range name)

                ( FieldAccessorName, Expression.RecordAccessFunction name ) ->
                    Just (rangeAtEnd range (String.length (String.dropLeft 1 name)))

                ( LambdaParameter index child, Expression.LambdaExpression lambda ) ->
                    patternListRange index child lambda.arguments

                ( LambdaBody child, Expression.LambdaExpression lambda ) ->
                    expressionRange child lambda.expression

                ( CaseSubject child, Expression.CaseExpression block ) ->
                    expressionRange child block.expression

                ( CaseBranch index child, Expression.CaseExpression block ) ->
                    case listItemAt index block.cases of
                        Just branch ->
                            branchRange child branch

                        Nothing ->
                            Nothing

                ( LetBinding index child, Expression.LetExpression block ) ->
                    case listItemAt index block.declarations of
                        Just binding ->
                            letBindingRange child binding

                        Nothing ->
                            Nothing

                ( LetBody child, Expression.LetExpression block ) ->
                    expressionRange child block.expression

                ( RecordSetter field occurrence child, Expression.RecordExpr fields ) ->
                    namedSetterRange field occurrence child fields

                ( UpdateBaseName, Expression.RecordUpdateExpression name _ _ ) ->
                    Just (Node.range name)

                ( UpdatedField field occurrence child, Expression.RecordUpdateExpression _ _ fields ) ->
                    namedSetterRange field occurrence child fields

                _ ->
                    Nothing


expressionListRange : Int -> ExprPath -> List (Node Expression) -> Maybe Range
expressionListRange index path items =
    case listItemAt index items of
        Just item ->
            expressionRange path item

        Nothing ->
            Nothing


letBindingRange : LetBindingPath -> Node Expression.LetDeclaration -> Maybe Range
letBindingRange path (Node range binding) =
    case ( path, binding ) of
        ( WholeLetBinding, _ ) ->
            Just range

        ( InLetSignature child, Expression.LetFunction function ) ->
            optionalSignatureRange child function.signature

        ( InLetImplementation child, Expression.LetFunction function ) ->
            implementationRange child function.declaration

        ( DestructuringPattern child, Expression.LetDestructuring pattern _ _ ) ->
            patternRange child pattern

        ( DestructuringBody child, Expression.LetDestructuring _ _ value ) ->
            expressionRange child value

        _ ->
            Nothing


branchRange : BranchPath -> Expression.Case -> Maybe Range
branchRange path branch =
    case path of
        WholeBranch ->
            Just (wholeBranchRange branch)

        BranchPattern child ->
            patternRange child branch.pattern

        BranchBody child ->
            expressionRange child branch.expression


wholeBranchRange : Expression.Case -> Range
wholeBranchRange branch =
    Range.combine [ Node.range branch.pattern, Node.range branch.expression ]


setterRange : SetterPath -> Expression.RecordExprField -> Maybe Range
setterRange path setter =
    case path of
        WholeSetter ->
            Just (wholeSetterRange setter)

        SetterName ->
            Just (Node.range setter.fieldName)

        SetterValue child ->
            expressionRange child setter.valueExpr


namedSetterRange : String -> Int -> SetterPath -> SeparatedSyntaxList Expression.RecordExprField -> Maybe Range
namedSetterRange name occurrence path fields =
    case namedItemAt setterFieldName name occurrence (separatedToList fields) of
        Just setter ->
            setterRange path setter

        Nothing ->
            Nothing


wholeSetterRange : Expression.RecordExprField -> Range
wholeSetterRange setter =
    Range.combine [ Node.range setter.fieldName, Node.range setter.valueExpr ]


setterFieldName : Expression.RecordExprField -> String
setterFieldName setter =
    Node.value setter.fieldName


patternRange : PatternPath -> Node Pattern -> Maybe Range
patternRange path source =
    case source of
        Node _ (Pattern.ParenthesizedPattern inner) ->
            patternRange path inner

        Node range pattern ->
            case ( path, pattern ) of
                ( WholePattern, _ ) ->
                    Just range

                ( VariableName, Pattern.VarPattern _ ) ->
                    Just range

                ( ConstructorPatternPart part, Pattern.NamedPattern name _ ) ->
                    let
                        qualifier =
                            String.join "." name.moduleName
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
                            Just (rangeAtStart { range | start = start } (String.length name.name))

                        ReferenceQualifier ->
                            if String.isEmpty qualifier then
                                Nothing

                            else
                                Just (rangeAtStart range (String.length qualifier))

                ( PatternArgument index child, Pattern.NamedPattern _ arguments ) ->
                    patternListRange index child arguments

                ( TuplePatternElement index child, Pattern.TuplePattern items ) ->
                    patternListRange index child (separatedToList items)

                ( ListPatternElement index child, Pattern.ListPattern items ) ->
                    patternListRange index child (separatedToList items)

                ( ConsHead child, Pattern.UnConsPattern head _ _ ) ->
                    patternRange child head

                ( ConsTail child, Pattern.UnConsPattern _ _ tail ) ->
                    patternRange child tail

                ( AliasedPattern child, Pattern.AsPattern inner _ _ ) ->
                    patternRange child inner

                ( PatternAliasName, Pattern.AsPattern _ _ name ) ->
                    Just (Node.range name)

                ( RecordPatternField index, Pattern.RecordPattern fields ) ->
                    case listItemAt index (separatedToList fields) of
                        Just (Node nameRange _) ->
                            Just nameRange

                        Nothing ->
                            Nothing

                _ ->
                    Nothing


patternListRange : Int -> PatternPath -> List (Node Pattern) -> Maybe Range
patternListRange index path items =
    case listItemAt index items of
        Just item ->
            patternRange path item

        Nothing ->
            Nothing


typeRange : TypePath -> Node TypeAnnotation -> Maybe Range
typeRange path (Node range annotation) =
    case ( path, annotation ) of
        ( WholeAnnotation, _ ) ->
            Just range

        ( TypeReferencePart part, TypeAnnotation.Typed (Node nameRange ( qualifier, name )) _ ) ->
            referenceRange part nameRange qualifier name

        ( TypeVariableName, TypeAnnotation.GenericType name ) ->
            Just (rangeAtStart range (String.length name))

        ( RecordExtensionName, TypeAnnotation.GenericRecord name _ _ ) ->
            Just (Node.range name)

        ( TypeArgument index child, TypeAnnotation.Typed _ arguments ) ->
            typeListRange index child arguments

        ( TupleTypeElement index child, TypeAnnotation.Tupled items ) ->
            typeListRange index child (separatedToList items)

        ( ArrowInput child, TypeAnnotation.FunctionTypeAnnotation argument _ _ ) ->
            typeRange child argument

        ( ArrowOutput child, TypeAnnotation.FunctionTypeAnnotation _ _ result ) ->
            typeRange child result

        ( RecordField name occurrence child, TypeAnnotation.Record fields ) ->
            namedTypeFieldRange name occurrence child fields

        ( ExtensibleRecordField name occurrence child, TypeAnnotation.GenericRecord _ _ (Node _ fields) ) ->
            namedTypeFieldRange name occurrence child fields

        _ ->
            Nothing


typeListRange : Int -> TypePath -> List (Node TypeAnnotation) -> Maybe Range
typeListRange index path items =
    case listItemAt index items of
        Just item ->
            typeRange path item

        Nothing ->
            Nothing


namedTypeFieldRange : String -> Int -> FieldPath -> SeparatedSyntaxList (Node TypeAnnotation.RecordField) -> Maybe Range
namedTypeFieldRange name occurrence path fields =
    case namedItemAt typeFieldName name occurrence (separatedToList fields) of
        Just field ->
            fieldRange path field

        Nothing ->
            Nothing


typeFieldName : Node TypeAnnotation.RecordField -> String
typeFieldName (Node _ field) =
    Node.value field.fieldName


fieldRange : FieldPath -> Node TypeAnnotation.RecordField -> Maybe Range
fieldRange path (Node range field) =
    case path of
        WholeField ->
            Just range

        FieldName ->
            Just (Node.range field.fieldName)

        FieldType child ->
            typeRange child field.fieldType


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
