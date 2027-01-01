
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2024..2026  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

INTERFACE FM3ExpImp

; IMPORT FM3Atom_OAChars 
; IMPORT FM3Base
; IMPORT FM3Globals 
; IMPORT FM3Messages 
; IMPORT FM3OpenArray_Char
; IMPORT FM3Scanner 
; IMPORT FM3Units 

; VAR CompAtomDict : FM3Atom_OAChars . T := NIL (* Interface names. *)
  (* Imported or exported interface names.  Only one of these for
     an entire compiler run.
  *) 

; VAR UnitRefMap : FM3Base . MapTyp
  (* Interface name atom to UnitRef.  Only one of these for
     an entire compiler run.
  *) 

; PROCEDURE GetInterface
    ( IdentChars : FM3OpenArray_Char . T
      (* ^Interface unit name, without file name suffix. *)  
    ; READONLY ReqPosition : FM3Base . tPosition
      (* ^v In the current unit of the to-be [ex/im]ported identifier. *) 
    ; ReqKind : FM3Base . UnitReqKindTyp 
    )
  : FM3Units . UnitTRefTyp
    (* ^The Desired interface. *)
  (* Compile or load the interface named by IdentChars, as appropriate. *) 

; PROCEDURE VerifyNotDuplicateExpImp 
    ( IntoUnitRef : FM3Units . UnitRefTyp
    ; NewIdentAtom : FM3Base . AtomTyp 
    ; ImportPosition : FM3Base . tPosition 
    ; DuplicatorKindText : TEXT 
    )
  : BOOLEAN (* Check passed. *) 
  (* Check that NewImportAtom does not duplicate one already [ex|im]ported. *)
  (* Emit error return FALSE, if failure. *) 

; PROCEDURE ImportDeclByIdent
    ( FromUnitTRef : FM3Units . UnitTRefTyp
    ; READONLY IdScanAttribute : FM3Scanner . tScanAttribute
      (* ^Containing info about the to-be-imported identifier. *) 
    )
  : BOOLEAN (* Success. *) 

; PROCEDURE ImportAS
    ( READONLY IntfScanAttr : FM3Scanner . tScanAttribute
    ; READONLY ASScanAttr : FM3Scanner . tScanAttribute
    )

; PROCEDURE ImportAllDecls
    ( FromUnitTRef :  FM3Units . UnitTRefTyp
    ; READONLY ExportPosition : FM3Base . tPosition
      (* ^Of the EXPORTS directive's identifier. *)
    )

; PROCEDURE Done ( ) 

; CONST NonTransitiveNote
    = FM3Messages . NLIndent
      & "(It's there via export/import,"
      & " but not transitively importable (2.5.1).)"

; PROCEDURE RenumberLoadedUnitExpImps
    ( IntoUnitTRef : FM3Units . UnitTRefTyp
    ; IntoReqPosition : FM3Base . tPosition
    ; IntoReqKind : FM3Base . UnitReqKindTyp 
    )
  : BOOLEAN (* Success *)
  (* This for when a precompiled interface has been loaded by an export or
     import.  Its precompiled [ex|im]ports can have different unit nos in this
     compile run, so patch proxies' UnitNos.  Some could also be flawed.
  *) 

; END FM3ExpImp
.

