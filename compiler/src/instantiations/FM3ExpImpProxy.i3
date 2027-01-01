
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2024..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *) 

INTERFACE FM3ExpImpProxy
(* For instantiating. *)
(* A way to refer to a declaration [ex|im]ported from a remote unit.
   Its contents are permanent, except of EipUnitN0, which changes upon
   reload of the compled remote unit. .
*)

; IMPORT Time 

; IMPORT FM3Base
; IMPORT FM3Globals

; CONST Brand = "FM3ExpImpProxy-1.0" 

; TYPE T
    = RECORD
        EipUnitFileName : TEXT := "" (* The remote unit [ex|im]ported. *)
      ; EipSrcFileHashL : FM3Base . HashLTyp := FM3Base . HashLNull
        (* /\ Of the version of the Remote interface this proxy
           \/ [ex|im]ports from.
        *)
      ; EipSrcFileTime : Time . T := FIRST ( Time . T ) 
      ; EipUnitNo := FM3Globals . UnitNoNull
          (* Current compilation's UnitNo of the remote unit. *) 
          (* ^Null means present but not usable. *)
      ; EipDeclNo := FM3Globals . DeclNoNull(* In the remote unit. *)
        (* DeclNoNull, if this is a reference to the unit itself. *)
      ; EipImportingUnitNo := FM3Globals . UnitNoNull
      ; EipUnitNameAtom : FM3Base . AtomTyp := FM3Base . AtomNull 
      ; EipImportingUnitPosition := FM3Base . PositionNull
        (* ^Of the EXPORTS or IMPORT ident that brought the decl in to
           the unit containing this proxy record.  Its position in the remote
           unit can be found in the remote unit's Decl node for it.
        *)
      ; EipReqKind := FM3Base . UnitReqKindTyp . UrkNull
      ; EipHasLocalErrors := FALSE
      ; EipHasimportedErrors := FALSE 
      END

; CONST ProxyNull
    = T { EipUnitFileName := "" 
        , EipSrcFileHashL := FM3Base . HashLNull
        , EipSrcFileTime := FIRST ( Time . T ) 
        , EipUnitNo := FM3Globals . UnitNoNull
          (* ^Null means present but not usable. *)
        , EipDeclNo := FM3Globals . DeclNoNull
        , EipImportingUnitNo := FM3Globals . UnitNoNull
        , EipUnitNameAtom := FM3Base . AtomNull 
        , EipImportingUnitPosition := FM3Base . PositionNull
        , EipReqKind := FM3Base . UnitReqKindTyp . UrkNull  
        , EipHasLocalErrors := FALSE
        , EipHasimportedErrors := FALSE 
        } 


; END FM3ExpImpProxy 
.
