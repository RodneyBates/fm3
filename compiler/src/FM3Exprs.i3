
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2024..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *) 

INTERFACE FM3Exprs

(* In-memory data structure for types and constant expressions.
   These may be anonymous or named by a local or [ex|im]port identifier. 
*)

(* An expression, as meant here, can be a part of what a declaration defines
   and can sometimes contain named references to other declarations.  Within
   a single scope, these can refer to each other left-to-right, right-to-left,
   and cyclically.  This can require an arbitrary mix of jumping leftward
   and rightward.  So we build in-memory, linked data structure for them.

   In Modula3, programmer-written constructs that define types
   are expressions along with value-computing expressions, and each can contain
   one of the other.  So they are all part of what's called "expressions".

   Some ExprTyps contain things that are not strictly expressions, but are
   needed as components, e.g. field lists. also data structure for them is
   defined here.
*)

(*  Expression equality and terminology:
   - Two expressions are *identical* if both refer to the same instance
     of an expression subtree.
   - An expression is *equality-eligible if it is free of errors and
     defines a type or a value that is constant, not necessarily limited to
     the Modula-3 sense of constant.  An ineligible expression is
     called *distinct*.
   - Two expressions are *equal* if they are equality-eligible and
     structurally equal to each other.
   - Equal expressions can be treated as interchangeable.  A group of
     interchangable expressions has a single *representative* that
     stands for them all.  Such a group need not be maximal.  Field
     ExpRepExprNo denotes an expression's representative, which can be
     itself. An eligible expression starts out its own representative
     in its own singleton group until some equalities might be discovered.
   - Rather than eagerly looking for equalities and maximal groups,
     expressions are put into groups lazily, as a side-effect of successful
     required equality checks, for use in future equality checks.  Some
     equalities may never need to be noticed.
*) 
     

; IMPORT Wr

; IMPORT IntSets 

; IMPORT FM3Base
; FROM   FM3Base IMPORT tPosition
; IMPORT FM3Globals
; IMPORT FM3LoTypes
; IMPORT FM3Parser 
; IMPORT FM3Scopes
; IMPORT FM3SrcToks
; IMPORT FM3Utils 
; TYPE DeclListTyp = FM3Globals . DeclListTyp (* Convenience. *) 
; TYPE OpcodeTyp = FM3Base .OpcodeTyp 

(* Types in the compiled code, not in the compiler. *)

; TYPE RelKindTyp = { RkEqual , RkSubtype }

(* Footnotes on ExprKinds:
     (1) Field assigned when ExprRecTyp record created (usually/always Pass2).
     (2) Assigned during resolve, after bottom-up resolve of children.
     (12) Assigned on creation of record that is created already resolved. 

(* Fields relevant to all ExprKinds: *) 
     (1) ExpPosition. ExpSelfExprNo, and ExpKind always
     (1) ExpRepExprNo < ExprNoFirstReal or = ExpSelfExprNo
         May change when expr is found equal to another. 
*) 

; TYPE ExprKindTyp (* What kind of definition are we expanding? *) 
   = { EkNull
     , EkAbsent (* Placeholder for any expr that is absent in source. *) 
     , EkInvalid (* Don't apply any further semantic processing. *) 

(* Fields relevant to specific expr kinds *) 
     , EkLiteral      (* (1)ExpScalarConstVal or ExpRefConstVal 
                         (1)ExpLoTypeInfoRef  
                         (1)ExpOpcode 
                         (1)ExpHash 
                         (1)ExpIsConst=TRUE  
                         (1)ExpConstValIsKnown=TRUE  
                         (1)ExpIsLegalRecursive=TRUE
                         (1)ExpState=EsResolved
                      *)
     , EkIdentRef     (*(1)ExpDotIdAtom*) 
     , EkQualIdentRef (*(1)ExpIdentDeclNo*) 
     , EkRemoteRef    (*(1)ExpRemoteUnitNo, ExpRemoteDeclNo*) 
     
     , EkEnumType     (*(1)ExpScope1*)
     , EkRecType      (*(1)ExpScope1*)
     , EkObjType      (*(1)ExpOpcode=StkRwOBJECT.*)
                      (*(1)ExpScope1.*)
                      (*(1)ExpBrandKind.*)
                      (*(2)Opnd1 is supertype. Opnd2 is brand.*)
     , EkArrayType    (*(1)ExpArrayTypeIsOpen,*)
                      (*(1)ExpOpcode=StkRwARRAY.(Needed?)*) 
                      (*(2)Opnd1 is subscript type, Opnd2 is element type.*)
     , EkSubrType     (* Subrange *)
                      (*(1)Opnd1 is lower bound. Opnd2 is upper bound. *) 
     , EkRefType      (*(1)ExpIsUntraced.*)
                      (*(1)ExpOpcode=StkRwREF(Needed?).*)
                      (*(2)Opnd1 is brand. Opnd2 is referent type.*) 
     , EkSupertype    (*Used only for an absent supertype of REF and OBJECT.*)
                      (*(1)ExpIsLegalRecursive=TRUE, ExpIsPresent=FALSE,
                           ExpState=EsResolved.
                      *)
     , EkBrand        (*(1)ExpIsLegalRecursive=TRUE, ExpIsPresent=TRUE,
                           ExpState=EsResolved.
                      *)
     , EkBuiltin      (*Distinguished by ExpOpcode.*)
     , EkANY          (*Special exprref for ANY. *)  

     , EkDot          (*(1)ExpDotIdtom.*)
                      (*(1)ExpOpnd1: [EkQualIdentRef|EkRemoteRef].*) 
     , EkUnOp         (*(1)ExpOpcode.*)
                      (*(2)ExpOpnd1.*) 
     , EkBinOp        (*(1)ExpOpcode.*)
                      (*(2)ExpOpnd1, ExpOpnd2.*) 
     , EkCall         (*(1)ExpArgList, ExpArgNo.*) 
                      (*(1)ExpRepExprNo=ExpExprNoDistinct*)
     , EkSubscript    (*(1)ExpArgList, ExpArgNo.*)
                      (*(1)ExpRepExprNo=ExpExprNoDistinct*)
     , EkNamed        (*(1)ExpIdAtom, Opnd1 is the expression.*) 

     , EkSignature    (* Treat as a procedure type. *)
                      (*(1)ExpRaisesANY. *) 
     , EkOverride 

     , EkType  (* Probably replace by a set of the above. *) 
     , EkValue (* Probably replace by a set of the above. *)
     } 
     
; TYPE Ekt = ExprKindTyp

; PROCEDURE ExprKindImage ( Kind : ExprKindTyp ) : TEXT 

; PROCEDURE ExprKindMessage ( Kind : ExprKindTyp ) : TEXT
  (* These are for constructing user messages. *) 

; TYPE ExprKindSetTyp = SET OF ExprKindTyp

; TYPE EkSetTyp = ExprKindSetTyp

; CONST EkSetValue = EkSetTyp
        { Ekt . EkLiteral 
        , Ekt . EkIdentRef 
        , Ekt . EkQualIdentRef 
        , Ekt . EkRemoteRef 
        , Ekt . EkDot 
        , Ekt . EkUnOp
        , Ekt . EkBinOp
        , Ekt . EkCall
        , Ekt . EkSubscript
(* TODO: EkNamed needs to look at the RHS kind. *) 
        } 

; CONST EkSetType = EkSetTyp { Ekt . EkType }

; CONST EkSetWScope = EkSetTyp (* These contain a scope. *) 
        { Ekt . EkEnumType
        , Ekt . EkSignature
        , Ekt . EkObjType
        , Ekt . EkRecType
        }

; CONST EkSetUniquableTypes = EkSetTyp 
       { Ekt . EkEnumType
       , Ekt . EkRecType
       , Ekt . EkArrayType
       , Ekt . EkObjType
       , Ekt . EkSubrType
       , Ekt . EkRefType
       , Ekt . EkSupertype
       (* There will never be >1 identical expr of kind EkBuiltin,
          since these are hard coded, thus not programmer-definable.
       *)
       } 

; CONST EkSetPossiblyConstants = EkSetTyp 
       { Ekt . EkLiteral
       , Ekt . EkDot
       , Ekt . EkUnOp 
       , Ekt . EkBinOp 
       , Ekt . EkCall
       , Ekt . EkSubscript 
       , Ekt . EkBrand
       } 

; CONST EkSetHasVarArgList = EkSetTyp
  (* i.e., list length is not a fixed property of the Kind.. *)  
       { Ekt . EkSignature
       , Ekt . EkCall
       , Ekt . EkSubscript 
       } 

; CONST EkSetBrand
    = EkSetValue + EkSetTyp { Ekt . EkNull (* Absent brand value *) }  

; CONST EkSetTypeOrValue = EkSetTyp { Ekt . EkValue , Ekt . EkValue } 

; PROCEDURE KindSetCard ( KindSet : ExprKindSetTyp ) : INTEGER 

; PROCEDURE ExprKindSetMessage ( KindSet : ExprKindSetTyp ) : TEXT 

; TYPE ExprStateTyp
    = { EsUnknown 
      , EsUnresolved
      , EsResolving
      , EsResolved
      }

; PROCEDURE ExprStateImage ( State : ExprStateTyp ) : TEXT 

; TYPE Est = ExprStateTyp

; PROCEDURE NewExprRef ( ) : ExprRefTyp 

; PROCEDURE RegisterExpr ( Expr : ExprRefTyp ; Mergeable : BOOLEAN )
  (* Do not register a static builtin expression (type or constant) . *) 

; TYPE ExprListElmtsTyp = REF ARRAY OF ExprRefTyp

; TYPE ExprListTyp
    = RECORD
        ElListRef : ExprListElmtsTyp := NIL 
      ; ElUnfilledCt : INTEGER := FIRST ( INTEGER ) 
        (* Filling R2L, unfilled elmts on left. *)
        (* FIRST ( INTEGER ) means unitialized. *)
      END 

; PROCEDURE InitExprList
    ( VAR (*IN OUT*) ExprList : ExprListTyp ; Ct : INTEGER ) 
  (* With all elements initialized to NIL. *) 

; PROCEDURE PrependExprList
    ( VAR (*IN OUT*) ExprList : ExprListTyp
    ; Elmt : ExprRefTyp
    ; ExpectedArgNo : INTEGER (* Arg Nos are 1-origin. *) 
    )

; PROCEDURE FinishExprList ( ExprList : ExprListTyp )
  (* Assert that it is exactly full. *) 

; PROCEDURE ArgNoOfExprList ( List : ExprListTyp ; No : INTEGER ) : ExprRefTyp 

; <*INLINE*>
  PROCEDURE ArgNoOfExpr ( Expr : ExprRefTyp ; No : INTEGER ) : ExprRefTyp 

; PROCEDURE ExprRefImage ( ExprRef : REFANY ) : TEXT 
  (* ExprNo, REF, and Position. *) 

; PROCEDURE DumpExpr
    ( Expr : ExprRefTyp
    ; WrT : Wr . T
    ; VAR (*IN OUT*) ExprNosDumped : IntSets . T
    )
  (* PRE: It's not already dumped. *)
  (* PRE: Expr header line already written. *) 
    
; PROCEDURE ExprImage ( Expr : ExprRefTyp ) : TEXT 
  (* Contents of the object. *)
  
; PROCEDURE ResolveNow
    ( Expr : ExprRefTyp ; ExprKind : ExprKindTyp ) : ExprStateTyp

; PROCEDURE ResolveEventually
    ( Expr : ExprRefTyp ; ExprKind : ExprKindTyp ) : ExprStateTyp

; TYPE ExprNoTyp = INTEGER
; CONST ExprNoNull = 0
; CONST ExprNoFirstReal = 1

(* Special ExprNo values used in field ExpRepExprNo: *) 
; CONST RepExprNoSingleton = - 2
; CONST RepExprNoDistinct = -1
  (* ExpRepExprNo = RepExprNoSingleton means there will never be another expr
     structurally equal to this one (because it is not definable by code being
     compiled, created only by internal compiler initialization code.
     
     ExpRepExprNo = RepExprNoDistinct means each expression instance is unique
     even if structurally equal to others. E.g. a value expression computed
     at runtime. 

     ExpRepExprNo >= ExprNoFirstReal denotes a representative expr node of a
     class of Exprs that are all structurally equal and interchangeable.
     E.g., type expressions and value expressions that have constant value.
  *)

; CONST ExprNoMax = LAST ( ExprNoTyp )

; CONST ExprBrand = "ExprRefTyp0.1"
; REVEAL FM3Globals . ExprRefTyp = BRANDED ExprBrand REF ExprRecTyp
; TYPE ExprRefTyp = REF ExprRecTyp

; TYPE ExprRecTyp
    = RECORD
        ExpStackLink : ExprRefTyp := NIL
        (* Deeper on stack is parent expression.*)
        (* NIL in root expression of a tree. *)
      ; ExpType : ExprRefTyp := NIL
      ; ExpRefConstVal : REFANY := NIL
      ; ExpScalarConstVal : LONGINT := 0L
      ; ExpLoTypeInfoRef : FM3LoTypes . LoTypeInfoRefTyp := NIL
      ; ExpReachedDeclNoSet : IntSets . T
        (* ^DeclNos of ids declared in the same open scope and reached on
            paths that do not allow recursive declaration .
        *)
      ; ExpHash : FM3Base . HashITyp := FM3Base . HashINull
      ; ExpOpnd1 : ExprRefTyp (* Left operand when binary. *)
      ; ExpOpnd2 : ExprRefTyp (* Right Operand when binary. *) 
      ; ExpOpnd3 : ExprRefTyp 
      ; ExpOpnd4 : ExprRefTyp 
        (* An expr rec can denote a unary operator, in which case we use this
           type with 2nd operand field just going unused.
          For an object type:  
            ExpOpnd1 is supertype, non-NIL even if defaulted. 
            ExpOpnd2 is brand, NIL if no BRANDED.
            ExpOpnd3 
            ExpOpnd4 
        *) 

      ; ExpBuiltinOpLtOpndKindsAllowed := ExprKindSetTyp { } 
      ; ExpBuiltinOpRtOpndKindsAllowed := ExprKindSetTyp { }
      ; ExpRangeBasexxx : ExprRefTyp := NIL 

        (* For:
           Array type: DclDefType is an element type.
           Array constructor: DclDefValue is element value. 
           Subscript: DclDefValue is element subscript expr.
           Record type: Field decls.  Also accessible thru' DclSelfScopeRef.
           Record constructor, record ref allocator:
             field values, possibly keyword. 
           Proc type: Formal decls.  Also accessible thru' DclSelfScopeRef.
           Call: actual values, possibly with keyword.
           Object type: DclIdAtom and DclDefValue denote an override.
           Revelation: TypeIdAtom, revealed as expr. 
        *)
      ; ExpArgList : ExprListTyp 
     (* ^Subscript types of array type
        [qual]idents of RAISES list. 
        subscript exprs of [ ] 
     *) 
      ; ExpObjBrandKind := FM3Parser . BrandKindTyp . BkNull 
      ; ExpScopeRef1 : FM3Scopes . ScopeRefTyp
        (* ^For named access and sometimes positional. *)
      ; ExpReachedRefNos : IntSets . T := NIL
        (* Excluding those that yield legal recursive decls. *) 

      ; ExpIdentDeclNo : FM3Globals . DeclNoTyp
        (* ^ABS ( ExpIdentDeclNo < 0 is builtin opcode). *)
      ; ExpRemoteUnitNo : FM3Globals . UnitNoTyp
      ; ExpRemoteDeclNo : FM3Globals . DeclNoTyp
      ; ExpPosition : tPosition := FM3Base . PositionNull
      ; ExpOpcode : OpcodeTyp := FM3SrcToks . RidNull
      ; ExpIdAtom : FM3Base . AtomTyp
      ; ExpBuiltinOpActualsCt : INTEGER
      ; ExpStackHt : INTEGER := 0
      ; ExpSelfExprNo : ExprNoTyp (* < 0 for builtin ops. *)
      ; ExpRepExprNo : ExprNoTyp := ExprNoNull 

      ; ExpDownKind := Ekt . EkNull (* Inherited. *) 
      ; ExpUpKind := Ekt . EkNull (* Synthesized. *) 
      ; ExpKind : ExprKindTyp := Ekt . EkNull
      ; ExpState : ExprStateTyp := Est . EsUnresolved

      ; ExpIsConst : BOOLEAN := FALSE
      ; ExpConstValIsKnown : BOOLEAN := FALSE
(* TODO ^ Can't we just use ExpState # Est . EsUnresolved for this? *)  
      ; ExpIsUsable : BOOLEAN := TRUE
      ; ExpIsLegalRecursive : BOOLEAN := FALSE
        (* ^But self or any containing expr could turn it TRUE. *) 
      ; ExpIsDesignator : BOOLEAN := FALSE
      ; ExpIsWritable : BOOLEAN := FALSE
      ; ExpIsPresent : BOOLEAN := TRUE  
      ; ExpArrayTypeIsOpen : BOOLEAN := FALSE
      ; ExpIsUntraced : BOOLEAN := FALSE 
      ; ExpRaisesANY : BOOLEAN := FALSE 
(*
      METHODS
        appendDump ( )  
      ; resolve ( ExprKind : ExprKindTyp ) : ExprStateTyp (* final. *)
*) 
      END (*ExprRecTyp*) 

; VAR (* So debugger can see it.*) ExprRecTypSize := BYTESIZE ( ExprRecTyp ) 

(* Expression operations: *)
(* Either a constant expression or one whose type is of interest. *) 

; TYPE ExprMapTyp = FM3Base . MapTyp
    (* Map ExprNoTyp to ExprRefTyp. One of these per Unit. *)

; PROCEDURE NewExprMap ( InitExprCt : ExprNoTyp ) : ExprMapTyp 

; PROCEDURE ExprRefOfExprNo ( ExprNo : ExprNoTyp ) : ExprRefTyp
  (* In the current unit. *) 

(* Stack of definitions refs. *)

(* Let's just make this one a linked stack. *) 
; VAR ExprStackTopObj : ExprRefTyp := NIL
; VAR ExprStackCt : INTEGER := 0
; VAR ExprTopDeclNo : INTEGER := 0
(* INVARIANT: (ExprStackTopObj = NIL) = (ExprTopDeclNo = 0). *)

; PROCEDURE PushExprStack ( NewExpr : ExprRefTyp )

; PROCEDURE PopExprStack ( ) : ExprRefTyp 

; PROCEDURE PruneExprStack ( ToDepth : INTEGER := 0 )

; PROCEDURE IsNumericType ( Expr : ExprRefTyp ) : BOOLEAN 

; END FM3Exprs
.

