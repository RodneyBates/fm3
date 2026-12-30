
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2023..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

INTERFACE FM3Units

; IMPORT Wr

; IMPORT IntSets
; IMPORT Time 
; IMPORT UniRd 
; IMPORT VarArray_Int_ExpImpProxy  
; IMPORT VarArray_Int_Refany 

; IMPORT FM3Atom_OAChars
; IMPORT FM3Atom_OAWideChars
; IMPORT FM3Atom_Text
; IMPORT FM3Base
; IMPORT FM3CLOptions
; IMPORT FM3ExpImpProxy
; IMPORT FM3Globals 
; IMPORT FM3OpenArray_Char
; IMPORT FM3SrcToks
; IMPORT FM3Utils 
; IMPORT RdBackFile

; TYPE UnitKindTyp
         = { UkNull
           , UkInterface
           , UkGenInterface
           , UkInstInterface 
           , UkModule
           , UkGenModule
           , UkInstModule
           }

; CONST UnitKindSetInterface
    = SET OF UnitKindTyp
        { UnitKindTyp . UkInterface 
        , UnitKindTyp . UkGenInterface 
        , UnitKindTyp . UkInstInterface
        } 

; CONST UnitKindSetModule
    = SET OF UnitKindTyp
        { UnitKindTyp . UkModule 
        , UnitKindTyp . UkGenModule 
        , UnitKindTyp . UkInstModule
        }

; PROCEDURE UnitKindImage ( Kind : UnitKindTyp ) : TEXT

; PROCEDURE UnitKindSectionNo ( Kind : UnitKindTyp ) : TEXT

(* Persistent info about a unit. Pickled when compiled.
   Reloaded when exported or imported and exists and is current.
*) 
; CONST UnitRefBrand = "UnitRef0.1"

; REVEAL FM3Globals . UnitRefTyp = BRANDED UnitRefBrand REF UnitTyp 
; TYPE UnitRefTyp = FM3Globals . UnitRefTyp
(* ^Avoiding cyclic imports. *) 

; TYPE UnitTyp
    = RECORD
        UntSrcFileSimpleName : TEXT := NIL (* Simple name *) 
      ; UntSrcFilePath : TEXT := NIL
      (* The UnitTTyp rec (below) exists before this UnitType rec, but the
         latter outlives the former (When written out), so each needs its
         own copy of the SrcFilePath.
      *) 
      ; UntUnitFileSimpleName : TEXT := NIL 
      ; UntUnitIdent : FM3OpenArray_Char . T := NIL 
      ; UntUnitIdentPos : FM3Base . tPosition := FM3Base . PositionNull 
      ; UntBuildDirPath : TEXT := NIL 
      (* ^Same for pass1 output, patch stack, and pass2 output files. *)
      
      (* UntSrcFileHashL and UntSrcFileTim duplicate similarly-named fields
         of UnitTTyp, because, at times, only one of the two exists.
      *) 
      ; UntSrcFileHashL : FM3Base . HashLTyp := FM3Base . HashLNull 
      ; UntSrcFileTime : Time . T := FIRST ( Time . T )
        (* ^Modification time of source file this unit was compiled from. *)

      ; UntPassNosDisAsmed : FM3CLOptions . PassNoSetTyp
          := FM3CLOptions . PassNoSetEmpty 
      ; UntPassNosDumped : FM3CLOptions . PassNoSetTyp
          := FM3CLOptions . PassNoSetEmpty 
      ; UntIdentAtomDict : FM3Atom_OAChars . T := NIL
          (* ^Identifiers occurring in the unit, but not reserved ids. *)   
      ; UntNumLitAtomDict : FM3Atom_OAChars . T := NIL (* Numeric literals. *)  
      ; UntCharsLitAtomDict : FM3Atom_OAChars . T := NIL (* TEXT literals. *) 
      ; UntWCharsLitAtomDict : FM3Atom_OAWideChars . T := NIL
          (* ^Wide TEXT literals. *)
      ; UntDeclMap : FM3Base . MapTyp := NIL
          (* ^DeclNo to <: of FM3Decls.DeclRefTyp.  All the decls in this
              unit, excluding erroneous duplicate decls.
          *) 
      ; UntExprMap : FM3Base . MapTyp := NIL
          (* ^ExprNo to ExprRef.  All the exprs in this unit. *) 
      ; UntScopeMap : FM3Base . MapTyp := NIL
          (* ScopeNo to ScopeRef.  All the scopes in this unit. *)
      ; UntExpImpIdSet : IntSets . T := NIL (* IntSets . Empty ( ) *) 
          (* ^Atoms of idents [ex/im]ported into this unit. *)  
      ; UntExpImpMap : VarArray_Int_ExpImpProxy . T 
          (* ^Unit Ident atom to ExpImpProxy. 
             We fill this and UntExpImpIdSet very early, during [ex|im]port
             processing of the unit, so exported and imported atoms will be
             compactly numbered.
          *)
          (* INVARIANT: Atom is in UntExpImpMap IFF in UntExpImpIdSet. *) 
      ; UntExpImpRefSetxxx : IntSets . T := NIL (* IntSets . Empty ( ) *) 
      ; UntScopeRef : FM3Globals . ScopeRefTyp := NIL  
          (* ^Contains IdAtoms of [ex|im]ports and decls known at
              unit's top level
          *)
      ; UntScanResult : INTEGER := - 1  
      ; UntParseResult : INTEGER (* Parse error count.*) 
      ; UntPass2Result : INTEGER := - 1
      ; UntPass3Result : INTEGER := - 1
      ; UntFirstTrueDeclNo : INTEGER := 1 
        (* ^In the unit's top-level scope.  As opposed to imported proxies,
            which are all lower-numbered. *)
      ; UntInfoCt := 0 
      ; UntWarningCt := 0
      ; UntCodeErrorCt := 0 (* Other compile errors. *)
      ; UntNextDeclNo : INTEGER := 1
      ; UntStdTok : FM3SrcToks . TokTyp := FM3Base . TokNull
        (* ^Derived from unit file name. *)
      ; UntKind := UnitKindTyp . UkNull 
      ; UntUnsafe : BOOLEAN := FALSE  
      ; UntHasStdUnitPragma : BOOLEAN := FALSE (* Has the FM3_STDUNIT pragma. *)
      END (*UnitTyp*)

; VAR (* So debugger can see it.*) UnitTypSize := BYTESIZE ( UnitTyp ) 

; CONST UnitNull
    = UnitTyp
        { UntSrcFileSimpleName := NIL 
        , UntSrcFilePath := NIL
        , UntUnitFileSimpleName := NIL 
        , UntUnitIdent := NIL 
        , UntUnitIdentPos := FM3Base . PositionNull 
        , UntBuildDirPath := NIL 
        , UntPassNosDisAsmed := FM3CLOptions . PassNoSetEmpty  
        , UntPassNosDumped := FM3CLOptions . PassNoSetEmpty 
        , UntIdentAtomDict := NIL
        , UntNumLitAtomDict := NIL 
        , UntCharsLitAtomDict := NIL 
        , UntWCharsLitAtomDict := NIL
        , UntDeclMap := NIL
        , UntExprMap := NIL
        , UntScopeMap := NIL
        , UntExpImpIdSet := NIL 
        , UntExpImpMap := NIL
        , UntExpImpRefSetxxx := NIL 
        , UntScopeRef := NIL  
        , UntScanResult := - 1  
        , UntParseResult := - 1 
        , UntPass2Result := - 1
        , UntPass3Result := - 1
        , UntInfoCt := 0
        , UntWarningCt := 0
        , UntCodeErrorCt := 0 
        , UntNextDeclNo := 1 
        , UntFirstTrueDeclNo := 1 
        , UntStdTok := FM3Base . TokNull
        , UntKind := UnitKindTyp . UkNull 
        , UntUnsafe := FALSE  
        , UntHasStdUnitPragma := FALSE 
        }

; PROCEDURE MakeUnitFieldsNull ( UnitRef : UnitRefTyp )
(* This is for finding what is causing pickling to crash the GC. *) 

(* Transient info about a unit. Present while the unit is in compilation
   or loaded after being compiled by a prior run.
*) 
; CONST UnitTRefBrand = "UnitTRef0.1"

; REVEAL FM3Globals . UnitTRefTyp = BRANDED UnitTRefBrand REF UnitTTyp 
; TYPE UnitTRefTyp = FM3Globals . UnitTRefTyp
(* ^Avoiding cyclic imports. *)

; TYPE UnitStateTyp 
       = { UsNull
         , UsNew 
         , UsSemNotFound   
         , UsSemNotOpened
         , UsSemBadHeader
         , UsSemBadPickle 
         , UsSemHeadRead
         , UsSemBadVersion 
         , UsSemLoaded
             (* obj file exists, was loaded earlier in this compile run,
                and is up to date WRC its src.
             *)
         , UsExporting
         , UsImporting
         , UsCompiling 
         , UsCompiled
            (* obj file exists in the compile package, was compiled earlier in
              this compile run, and is thus up to date WRT src.
            *)
         }

; PROCEDURE UnitStateImage ( State : UnitStateTyp ) : TEXT

; CONST UnitStateSetUsable
        = SET OF UnitStateTyp
            { UnitStateTyp . UsCompiled 
            , UnitStateTyp . UsSemLoaded
            } 

; PROCEDURE UnitReqKindImage ( Kind : FM3Base . UnitReqKindTyp ) : TEXT 

; PROCEDURE UnitReqKindTag ( Kind : FM3Base . UnitReqKindTyp ) : TEXT
  (* For use in messages. *) 

; TYPE UnitTTyp
    = RECORD
        UttStackLink : UnitTRefTyp := NIL
      ; UttUnitRef : UnitRefTyp := NIL
      ; UttSrcFilePath : TEXT 
      (* This UnitTTyp rec exists before the UnitType rec (above), but the
         latter outlives the former (When written out), so each needs its
         own copy of the SrcFilePath.
      *) 
      ; UttSrcUniRdT : UniRd . T := NIL 
      ; UttLogWrT : Wr . T := NIL
      
      (* UttSrcFileHashL and UttSrcFileTime duplicate similarly-named fields
         of UnitTyp, because, at times, only one of the two exists. UnitTTyp 
         record holds them temporarily before reading entire sem file pickle.
      *) 
      ; UttSrcFileHashL : FM3Base . HashLTyp := FM3Base . HashLNull 
      ; UttSrcFileTime : Time . T := FIRST ( Time . T )

      ; UttPatchStackSimpleName : TEXT := NIL
      ; UttPatchStackRdBack : RdBackFile . T := NIL
      ; UttMaxPatchStackDepth : LONGINT := 0L
      ; UttPatchStackEmptyCoord : LONGINT := 0L
        (* ^Value of RdBackFile.LengthL when conceptually empty, but may be
           nonzero, on account of file tag, length, etc. *) 
      ; UttPatchStackTopCoord : LONGINT := 0L

(*TODO: box up pass-dependent groups like this one.  Maybe heap-allocate. *)  
      ; UttPass1OutSimpleName : TEXT := NIL
      ; UttPass1OutRdBack : RdBackFile . T := NIL
      ; UttPass1OutDataLength : LONGINT := 0L
        (* ^Excludng final boilerplate tokens. *) 
      ; UttMaxPass1OutLength : LONGINT := 0L 
      ; UttPass1OutEmptyCoord : LONGINT := 0L
      ; UttPass2OutSimpleName : TEXT := NIL 
      ; UttPass2OutRdBack : RdBackFile . T := NIL
      ; UttMaxPass2OutLength : LONGINT := 0L 
      ; UttPass2OutEmptyCoord : LONGINT := 0L

      ; UttPass3OutSimpleName : TEXT := NIL 
      ; UttPass3OutRdBack : RdBackFile . T := NIL
      ; UttMaxPass3OutLength : LONGINT := 0L 
      ; UttPass3OutEmptyCoord : LONGINT := 0L

      ; UttUnitOutSimpleName : TEXT := NIL 

      ; UttImportsUnitTRef : UnitTRefTyp := NIL 
          (* ^The unit this one is in process of [ex|im]porting.
              Temporary, during the process.
          *) 
      ; UttExpUnitSet : IntSets . T := NIL (* IntSets . Empty ( ) *)
          (* Unit Nos of units exported by this unit. *) 
      ; UttExprStackBaseCt : INTEGER := 0 
          (* TOS Subscript at beginning and end of unit compile. *) 
      ; UttScopeDeclStackBaseCt : INTEGER := 0 
          (* TOS Subscript at beginning and end of unit compile. *) 
      ; UttLookupScopeStackBaseCt : INTEGER := 0 
          (* TOS Subscript at beginning and end of unit compile. *) 
      ; UttStackDepth : INTEGER := 0
          (* ^Where on the units stack this UnitTRef is. *) 
      ; UttSelfUnitNo : FM3Globals . UnitNoTyp := FM3Globals . UnitNoNull
          (* ^Self-referential. *)
      ; UttUnitNameAtom := FM3Base . AtomNull 
      ; Utt1stReqPosition := FM3Base . PositionNull
      ; Utt1stReqKind := FM3Base . UnitReqKindTyp . UrkNull
      ; UttState := UnitStateTyp . UsNull
      ; UttInExpImpCycle : BOOLEAN := FALSE
      ; UttHasExpImpErrors := FALSE
        (* ^Only errors that make some [ec|im]port unusable.
            Not including errors involving validly [ex|im]ported interfaces.
        *) 
      END (*UnitTTyp*)

; VAR (* So debugger can see it.*) UnitTTypSize := BYTESIZE ( UnitTTyp ) 

; <*INLINE*>
  PROCEDURE UnitTRefOfUnitNo ( UnitNo : FM3Globals . UnitNoTyp ) : UnitTRefTyp
  (* Mainly for convenient calling by a debugger. *) 

; PROCEDURE UnitTRefImage ( UnitTRef : UnitTRefTyp ; ShowFields := FALSE )
    : TEXT 
  (* UnitNo, REF, and source file path. *) 
  
; VAR UnitsAtomDict : FM3Atom_Text . T
        (* ^Just one in entire compiler run.  Map source file simple names as 
            TEXTS directly to unit numbers, which will be compact. See
            comments in FM3Scope.i3.
        *) 
; VAR UnitsAtomInitSize := 50
; VAR UnitTMap : VarArray_Int_Refany . T 
    (* Only one UnitTMap in a compile.  Maps both IdAtoms from UnitsAtomDict
       and unit numbers (which have the same value) directly into UnitTRefs.
    *)
    (* INVARIANT: Atom is in UnitTMap IFF its in UnitsAtomDict. *) 

; CONST ExpImpProxyNull
    = FM3ExpImpProxy . T
        { EipUnitFileName := "" 
        , EipUnitNo := FM3Globals . UnitNoNull
          (* ^Null means present but not usable. *)
        , EipDeclNo := FM3Globals . DeclNoNull
        , EipImportingUnitNo := FM3Globals . UnitNoNull
        , EipUnitNameAtom := FM3Base . AtomNull 
        , EipImportingUnitPosition := FM3Base . PositionNull
        , EipReqKind := FM3Base . UnitReqKindTyp . UrkNull  
        } 

; PROCEDURE NewUnitTRef ( ) : UnitTRefTyp
  (* Allocate a UnitTTyp (transient), initialize non-constant fields, 
     give it a UnitNo, and put into UnitTMap.
  *)

; PROCEDURE NewUnitRef ( ) : UnitRefTyp
  (* Allocate a UnitTyp (persistent), & Initialize non-constant fields. *) 

; PROCEDURE UnitRefIdImage ( UnitRef : UnitRefTyp ) : TEXT 

; PROCEDURE AllocateDeclNos ( Count : INTEGER ) : INTEGER 
  (* Allocate a contiguous range of Count Decl numbers, unique
     within the current unit, and return thxe lowest number.
  *) 

; PROCEDURE IdAtomText ( IdAtom : FM3Base . AtomTyp ) : TEXT
  (* In the current unit. *)

(* Single things relevant to the whole compiler run: *)

; VAR UnitTStackTopRef : UnitTRefTyp := NIL 
    (* One UnitStack in a run of the compiler. *)
    (* This is the Unit curently being worked-on. *) 
    
; PROCEDURE PushUnitT ( UnitTRef : UnitTRefTyp ) 

; PROCEDURE PopUnitT ( ) : UnitTRefTyp

; PROCEDURE CacheTopUnitValues ( )
  (* Cache some fields of top unit in global variables for faster access. *) 

; PROCEDURE CurrentUnitIsModule ( ) : BOOLEAN 

; PROCEDURE CharsOfIdentAtom
    ( UnitTRef : UnitTRefTyp ; Atom : FM3Base . AtomTyp )
  : FM3Atom_OAChars . KeyTyp (* Which is ARRAY OF CHAR. *) 
;
 END FM3Units


.

