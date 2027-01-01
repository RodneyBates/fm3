     
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2024..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

MODULE  FM3Compile

(* Overall build and compilation process. *) 

; IMPORT Atom 
; IMPORT File 
; IMPORT FileRd 
; IMPORT FileWr 
; IMPORT Fmt
; IMPORT OSError 
; IMPORT Pathname
; IMPORT Pickle2 AS Pickle
; IMPORT Rd
; IMPORT Stdio
; IMPORT Text 
; IMPORT Thread 
; IMPORT Time 
; IMPORT UniRd
; IMPORT Wr

; IMPORT IntSets
; IMPORT IntRanges AS Ranges_Int 

; IMPORT FM3Atom_OAChars 
; IMPORT FM3Atom_Text 
; IMPORT FM3Base
; IMPORT FM3CLOptions
; IMPORT FM3CLToks  
; IMPORT FM3Decls 
; IMPORT FM3DisAsm
; IMPORT FM3ExpImp 
; IMPORT FM3Exprs 
; IMPORT FM3Files 
; IMPORT FM3Globals
; IMPORT FM3Messages 
; IMPORT FM3Pass1
; IMPORT FM3Pass2
; IMPORT FM3Scopes 
; IMPORT FM3SharedGlobals
; IMPORT FM3SharedUtils
; IMPORT FM3SrcToks
; IMPORT FM3Dict_Text_Int 
; IMPORT FM3Units
; IMPORT FM3UnsafeUtils 
; IMPORT FM3Utils
; IMPORT RdBackFile
; IMPORT VarArray_Int_ExpImpProxy 
; IMPORT VarArray_Int_Refany

; TYPE Sfx = FM3Files . SuffixTyp 
; TYPE Urkt = FM3Base . UnitReqKindTyp
; TYPE Ust = FM3Units . UnitStateTyp

(*EXPORTED.*)
; PROCEDURE GetUnitTRefOfFileName ( SrcFilePath : TEXT )
  : FM3Units . UnitTRefTyp
  (* If it doesn't already exist, allocate the UnitTTyp, set UttState := UstNew,
     and just enough fields to serve as a handle for the unit. 
  *) 
  (* POST: Result, if # NIL, references a UnitTTyp that is found in
           FM3Units . UnitTMap, whose source file simple name atom occurs in
           FM3Units . UnitsAtomDict, and has fields UttSrcFilePath and 
           UttUnitNameAtom set.
           If it doesn't already exist, allocate the UnitTTyp and
           set UttState := UstNew. 
  *) 

  = VAR LSimpleName : TEXT
  ; VAR LUnitTRef : FM3Units . UnitTRefTyp
  ; VAR LUnitNameAtom : FM3Base . AtomTyp 

  ; BEGIN (* GetUnitTRefOfFileName *) 
      IF SrcFilePath = NIL THEN RETURN NIL END (*IF*) 
    ; LSimpleName := Pathname . Last ( SrcFilePath )
    ; IF LSimpleName = NIL OR Text . Length ( LSimpleName ) <= 0
      THEN RETURN NIL
      END (*IF*)  
    ; LUnitNameAtom  
        := FM3Atom_Text . MakeAtom  
             ( FM3Units . UnitsAtomDict
             , LSimpleName
             , HashIVal := FM3Base . HashINull 
             )
    ; LUnitTRef 
        := VarArray_Int_Refany . Fetch ( FM3Units . UnitTMap , LUnitNameAtom )
     (* ^Implied NARROW *)
    ; IF LUnitTRef = NIL
      THEN
        LUnitTRef := FM3Units . NewUnitTRef ( )
      ; LUnitTRef ^ . UttSrcFilePath := SrcFilePath 
      ; LUnitTRef ^ . UttUnitNameAtom := LUnitNameAtom  
      ; LUnitTRef ^ . UttState := Ust . UsNew 
      ; LUnitTRef ^ . UttImportsUnitTRef := NIL 
      ; VarArray_Int_Refany . Assign
          ( FM3Units . UnitTMap , LUnitNameAtom , LUnitTRef )
      END (*IF*)
    ; RETURN LUnitTRef 
    END GetUnitTRefOfFileName

; VAR GSrcFileDirIsShown := FALSE 

; PROCEDURE SrcFileDirOnce ( ) : TEXT  

  = BEGIN
      IF GSrcFileDirIsShown THEN RETURN "" END (*IF*) 
    ; GSrcFileDirIsShown := TRUE
    ; RETURN
        FM3Messages . NLIndent
        & "Look for source files in "
        & FM3CLOptions . PkgDirAbsName 
    END SrcFileDirOnce

; VAR GExpImpPkgListIsShown := FALSE 

; PROCEDURE ExpImpPkgListImageOnce ( ) : TEXT
  (* Once per compiler execution.  Otherwise "" *)  

  = BEGIN
      IF GExpImpPkgListIsShown THEN RETURN "" END (*IF*) 
    ; GExpImpPkgListIsShown := TRUE
    ; RETURN
        FM3Messages . NLIndent2
        & "Library packages are sought in:"
        & FM3Messages . NLIndent2 
        & FM3Utils . ListImage
            ( FM3CLOptions . ImportPkgDirList ^ 
            , Prefix := FM3Messages . Indent2Prefix 
            ) 
        & "."
    END ExpImpPkgListImageOnce

; VAR GStdUnitNames : FM3Dict_Text_Int . FixedTyp 

; PROCEDURE InitStdUnitNames ( )

  = VAR LUnitName : TEXT

  ; BEGIN (*InitStdUnitNames*)
      GStdUnitNames
        := FM3Dict_Text_Int . NewFixed
             ( FM3SrcToks . StkMaxStdIntf - FM3SrcToks . StkMinStdIntf + 1 ) 
    ; FOR RTok := FM3SrcToks . StkMinStdIntf TO FM3SrcToks . StkMaxStdIntf
      DO
        LUnitName := FM3SrcToks . Image ( RTok )
      ; FM3Dict_Text_Int . InsertFixed
           ( GStdUnitNames , LUnitName , FM3Base . HashINull , RTok )
      END (*FOR*)
    ; FM3Dict_Text_Int . FinalizeFixed ( GStdUnitNames ) 
    END InitStdUnitNames

; PROCEDURE IsStdUnitFileName  ( UnitFileName : TEXT ) : BOOLEAN 

  = VAR LSimpleName : TEXT
  ; VAR LBaseName : TEXT
  ; VAR LTok : FM3SrcToks . TokTyp

  ; BEGIN (*IsStdUnitFileName*) 
      LSimpleName := Pathname . Last ( UnitFileName )
    ; IF Text . Equal ( LSimpleName , "Main.m3" )
      THEN (* Special case: Unit name is std, but not the module. *)  
        RETURN FALSE 
      END (*IF*) 
    ; LBaseName := Pathname . Base ( LSimpleName ) 
    ; RETURN FM3Dict_Text_Int . LookupFixed
          ( GStdUnitNames , LBaseName , FM3Base . HashINull , (*OUT*) LTok )
   END IsStdUnitFileName  

; PROCEDURE StdUnitTok ( UnitFileName : TEXT ) : FM3SrcToks . TokTyp  

  = VAR LSimpleName : TEXT
  ; VAR LBaseName : TEXT
  ; VAR LTok : FM3SrcToks . TokTyp

  ; BEGIN
      LSimpleName := Pathname . Last ( UnitFileName )
    ; IF Text . Equal ( LSimpleName , "Main.m3" )
      THEN (* Special case: Unit name is std, but not the module. *) 
        RETURN FM3Base . TokNull
      END (*IF*) 
    ; LBaseName := Pathname . Base ( LSimpleName ) 
    ; IF NOT FM3Dict_Text_Int . LookupFixed
           ( GStdUnitNames , LBaseName , FM3Base . HashINull , (*OUT*) LTok )
      THEN LTok := FM3Base . TokNull
      END  (*IF*)
    ; RETURN LTok
    END StdUnitTok 

(*EXPORTED*) 
; PROCEDURE MakePassFileCopy
    ( UnitTRef : FM3Units . UnitTRefTyp
    ; PassFileSuffix : TEXT
    ; RdBackFileT : RdBackFile . T  
    )
(*COPY:*) 
  (* This has to be done early, while the pass's RdBack file is
     at its right end.  This is before we know whether the copy
     will be needed.
  *) 

  = VAR LPassFileSimpleName : TEXT 
  ; VAR LPassFileFullName : TEXT 
  ; VAR LCopyFullName : TEXT
  
  ; BEGIN
      LPassFileSimpleName
        := Pathname . Join
             ( NIL , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName
             , PassFileSuffix
             )
    ; LPassFileFullName
        := Pathname . Join
             ( UnitTRef ^ . UttUnitRef ^ . UntBuildDirPath
             , LPassFileSimpleName , NIL
             )
    ; LCopyFullName 
        := Pathname . Join
             ( NIL , LPassFileFullName , FM3Globals . CopyFileSuffix ) 
    ; RdBackFile . Copy 
        ( RdBackFileT , LCopyFullName , - 1L )
    END MakePassFileCopy 

(*EXPORTED*) 
; PROCEDURE DisAsmPassFile
    ( UnitTRef : FM3Units . UnitTRefTyp
    ; PassFileSuffix : TEXT
    ; L2R : BOOLEAN
    ) 
  RAISES { RdBackFile . BOF }
  (* PRE: A dispensible .Copy file exists in the build directory. *)
(*COPY:*) 
  (* POST: The disassembly file has been written in the build directory. *)

  = VAR LPassFileFullName : TEXT 
  ; VAR LDisAsmFileFullName : TEXT
  ; VAR LDisAsmWrT : Wr . T
  ; VAR LSaveCoord : LONGINT 
  ; VAR LRdBack : RdBackFile . T
  
  ; <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN
      LPassFileFullName
        := Pathname . Join
             ( UnitTRef ^ . UttUnitRef ^ . UntBuildDirPath
             , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName 
             , PassFileSuffix
             )
    ; LDisAsmFileFullName
        := Pathname . Join
             ( NIL , LPassFileFullName , FM3Globals . DisAsmFileSuffix ) 
    ; LDisAsmWrT := FileWr . Open ( LDisAsmFileFullName )
    ; LRdBack := RdBackFile . Open ( LPassFileFullName )
    (* ^Skip using the copy. *)
    ; LSaveCoord := RdBackFile . LengthL ( LRdBack )
    ; EVAL RdBackFile . Seek ( LRdBack , RdBackFile . MaxLengthL ( LRdBack ) )  

    ; TRY
        FM3DisAsm . DisAsmWOperands ( LRdBack , LDisAsmWrT , L2R )
      ; EVAL RdBackFile . Seek ( LRdBack , LSaveCoord )  
    
      ; RdBackFile . Close ( LRdBack , - 1L )      
      ; Wr . Close ( LDisAsmWrT ) 
      EXCEPT
      | RdBackFile . BOF
        => 
          FM3Messages . InfoArr
            ( ARRAY OF REFANY
                { "Unable to complete disassembly file  "
                , LDisAsmFileFullName
                }
            )
        ; RdBackFile . Close ( LRdBack , - 1L )      
        ; Wr . Close ( LDisAsmWrT ) 
      END (*EXCEPT*)

    END DisAsmPassFile

(* --------- Sequentially dumping anything with an FM3Base . MapTyp ---------*) 

; TYPE DumpInfoObj
    = OBJECT
        DpiUnitRef : FM3Units . UnitRefTyp 
      ; DpiMap : FM3Base . MapTyp
      ; DpiTypeLabel : TEXT
      METHODS
        DpiDump ( Ref : REFANY ; WrT : Wr . T ) := DpiMethNIL  
      END 

; PROCEDURE DpiMethNIL 
    ( <*UNUSED*> Info : DumpInfoObj ; <*UNUSED*> Ref : REFANY ; WrT : Wr . T )   
    (* Dispatched-to. *) 

  = <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN (*DpiMethNIL*) 
      Wr . PutText ( WrT , " is NIL " )
    ; Wr . PutText ( WrT , Wr . EOL ) 
    END DpiMethNIL

; PROCEDURE DpiMethScope
    ( <*UNUSED*> Info : DumpInfoObj ; Ref : REFANY ; WrT : Wr . T )
  (* Dispatched-to. *)
  = VAR LScopeRef : FM3Scopes . ScopeRefTyp

  ; BEGIN (*DpiMethScope*) 
      LScopeRef := Ref (* Implied NARROW. *)
    ; FM3Scopes . DumpScope
        ( LScopeRef
        , WrT
        , DoFields := TRUE (* The dump will end with a NL. *) 
        , DefaultFields := FALSE
        , Prefix := "  "
        ) 
    END DpiMethScope

(*EXPORTED.*)
; PROCEDURE DumpScopes ( UnitRef : FM3Units . UnitRefTyp ) 

  = VAR LInfo : DumpInfoObj 

  ; BEGIN (*DumpScopes*)
      LInfo 
        := NEW ( DumpInfoObj 
               , DpiUnitRef := UnitRef 
               , DpiMap := UnitRef ^ . UntScopeMap 
               , DpiTypeLabel := "Scope"
               , DpiDump := DpiMethScope 
               )
    ; DumpMappedRecs ( LInfo )
    END DumpScopes 
         
; PROCEDURE DpiMethDecl
    ( <*UNUSED*> Info : DumpInfoObj ; Ref : REFANY ; WrT : Wr . T )
  (* Dispatched-to. *)
  = VAR LDeclRef : FM3Decls . DeclRefTyp

  ; BEGIN (*DpiMethDecl*)
      LDeclRef := Ref (* Implied NARROW. *)
    ; FM3Decls . DumpDecl
        ( LDeclRef
        , WrT
        , DoFields := TRUE (* The dump will end with a NL. *) 
        , DefaultFields := FALSE
        ) 
    END DpiMethDecl

(*EXPORTED.*)
; PROCEDURE DumpDecls ( UnitRef : FM3Units . UnitRefTyp ) 

  = VAR LInfo : DumpInfoObj 

  ; BEGIN (*DumpDecls*)
      LInfo 
        := NEW ( DumpInfoObj 
               , DpiUnitRef := UnitRef 
               , DpiMap := UnitRef ^ . UntDeclMap 
               , DpiTypeLabel := "Decl"
               , DpiDump := DpiMethDecl
               )
    ; DumpMappedRecs ( LInfo )
    END DumpDecls 
         
; PROCEDURE DumpMappedRecs ( Info : DumpInfoObj ) 

  = VAR LFileSuffix : TEXT
  ; VAR LFileFullName : TEXT
  ; VAR LWrT : Wr . T
  ; VAR LRange : Ranges_Int . RangeTyp 
  
  ; <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN (*DumpMappedRecs*)
      LFileSuffix := Info . DpiTypeLabel & "s" 
    ; LFileFullName 
        := Pathname . Join
             ( Info . DpiUnitRef ^ . UntBuildDirPath
             , Info . DpiUnitRef ^ . UntSrcFileSimpleName 
             , LFileSuffix   
             )
    ; LWrT := FileWr . Open ( LFileFullName )
    ; Wr . PutText ( LWrT , "Dump of unit " )
    ; Wr . PutText ( LWrT , LFileSuffix )
    ; Wr . PutText ( LWrT , " of " )
    ; Wr . PutText ( LWrT , Info . DpiUnitRef ^ . UntSrcFileSimpleName ) 
    ; Wr . PutText ( LWrT , Wr . EOL ) 
    ; Wr . PutText
        ( LWrT , "Most fields equal to their default values are omitted." )
    ; Wr . PutText ( LWrT , Wr . EOL ) 
    ; Wr . PutText ( LWrT , Wr . EOL ) 
    
    ; IF Info . DpiMap = NIL
      THEN
        Wr . PutText ( LWrT , "<NIL " )
      ; Wr . PutText ( LWrT , Info . DpiTypeLabel )
      ; Wr . PutText ( LWrT , " map>" )
      ; Wr . PutText ( LWrT , Wr . EOL ) 
      ELSE
        LRange := VarArray_Int_Refany . TouchedRange ( Info . DpiMap ) 
      ; FOR RRecNo := LRange . Lo TO LRange . Hi
        DO
(* CHECK: Duplicated inside FM3Decls . DumpDecl :
          Wr . PutText ( LWrT , Info . DpiTypeLabel )
        ; Wr . PutText ( LWrT , " No " )
        ; Wr . PutText ( LWrT , Fmt . Int ( RRecNo ) )
        *)
          WITH WRefAny = VarArray_Int_Refany . Fetch ( Info . DpiMap , RRecNo )
          DO
            IF WRefAny = NIL
            THEN
              Wr . PutText ( LWrT , Info . DpiTypeLabel )             
            ; Wr . PutText ( LWrT , " no " )             
            ; Wr . PutText ( LWrT , Fmt . Int ( RRecNo ) ) 
            ; Wr . PutText ( LWrT , " has a NIL ref." )             
            ; Wr . PutText ( LWrT , Wr . EOL ) 
            ELSE
              Wr . PutText ( LWrT , Info . DpiTypeLabel ) 
            ; Wr . PutText ( LWrT , " map element no ") 
            ; Wr . PutText ( LWrT , Fmt . Int ( RRecNo ) ) 
            ; Wr . PutChar ( LWrT , ':' )             
            ; Wr . PutText ( LWrT , Wr . EOL ) 
            ; Info . DpiDump ( WRefAny , LWrT )
            END (*IF*) 
          ; Wr . PutText ( LWrT , Wr . EOL ) (* Blank line after each record. *)
          END (*WiTH *)
        END (*FOR*)
      END (*IF*) 
    ; Wr . PutText ( LWrT , "End dump of unit " )
    ; Wr . PutText ( LWrT , LFileSuffix )
    ; Wr . PutText ( LWrT , " of " )
    ; Wr . PutText ( LWrT , Info . DpiUnitRef ^ . UntSrcFileSimpleName ) 
    ; Wr . PutText ( LWrT , Wr . EOL ) 
    ; Wr . PutText ( LWrT , Wr . EOL ) 
    ; Wr . Close ( LWrT ) 
    END DumpMappedRecs 

(* ------------------------------ Dumping Exprs. ---------------------------- *) 
      
(*EXPORTED*)
; PROCEDURE DumpPassExprs
    ( UnitTRef : FM3Units . UnitTRefTyp ; PassFileSuffix : TEXT )
  (* As they are when this is called.  After a particular pass. *)
(* REVIEW: Do we ever write sem file > once, after different passes?
           Do we need a pass file suffix?
*) 

  = VAR LPassFileName : TEXT 
  ; VAR LExprsFileFullName : TEXT
  ; VAR LExprNosDumped : IntSets . T 
  ; VAR LExprMap : FM3Base . MapTyp
  ; VAR LWrT : Wr . T
  
  ; <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN
      LPassFileName
        := Pathname . Join
             ( UnitTRef ^ . UttUnitRef ^ . UntBuildDirPath
             , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName 
             , PassFileSuffix
             )
    ; LExprsFileFullName 
        := Pathname . Join
             ( NIL , LPassFileName , FM3Globals . ExprsFileSuffix ) 
    ; LWrT := FileWr . Open ( LExprsFileFullName )
    ; LExprMap := UnitTRef ^ . UttUnitRef ^ . UntExprMap
    ; IF LExprMap = NIL
      THEN
        Wr . PutText ( LWrT , "<No expression map>" )
      ; Wr . PutText ( LWrT , Wr . EOL ) 
      ELSE
        LExprNosDumped := IntSets . Empty ( ) 
      ; FOR RExprNo
            := VarArray_Int_Refany . TouchedRange ( LExprMap ) . Lo
            TO  VarArray_Int_Refany . TouchedRange ( LExprMap ) . Hi
        DO IF NOT IntSets . IsElement ( RExprNo , LExprNosDumped )
          THEN Wr . PutText ( LWrT , "From unit expression map, Expr No " )
          ; Wr . PutText ( LWrT , Fmt . Int ( RExprNo ) )
          ; Wr . PutChar ( LWrT , ' ' )
          ; TYPECASE VarArray_Int_Refany . Fetch ( LExprMap , RExprNo ) OF
            | NULL
            =>  Wr . PutText ( LWrT , "NIL" )
              ; Wr . PutText ( LWrT , Wr . EOL )

            | FM3Exprs . ExprRefTyp ( TExpr )
            =>  Wr . PutText ( LWrT , FM3Utils . RefanyImage ( TExpr ) ) 
              ; Wr . PutText ( LWrT , Wr . EOL ) 
              ; FM3Exprs . DumpExpr ( TExpr , LWrT , (*IN OUT*) LExprNosDumped )

            ELSE
              Wr . PutText ( LWrT , "<notExprRefTyp>" )
            ; Wr . PutText ( LWrT , Wr . EOL )
            END (*TYPECASE*)
          ; Wr . PutText ( LWrT , Wr . EOL )
          END (*IF*) 
        END (*FOR*)
      END (*IF*) 
    ; Wr . Close ( LWrT ) 
    END DumpPassExprs 

; CONST PassNoSuffixes
    = ARRAY FM3CLOptions . PassNoTyp OF TEXT
        { "<PassNoNull>"
        , FM3Globals . Pass1OutSuffix 
        , FM3Globals . Pass2OutSuffix
        , "<PassNoNull>"
        , ..
        } 

(*EXPORTED*) 
; PROCEDURE CleanPassFilesAndCopies ( UnitTRef : FM3Units . UnitTRefTyp )
  (* Only after all passes have been run do we know what pass file
     copies are still hanging around from a prior compile run.  Delete them.
     Also, the existence of a copy file implies that no disassembly file was
     written during this pass, which in turn implies an existing disassembly
     file is a leftover from a previous compile.  Delete it too.
  *)

(*TODO: simpify this now that we don't have to make file copies. *) 

  = VAR LPassFileFullName : TEXT
  ; VAR LCopyFileFullName : TEXT

  ; BEGIN (*CleanPassFilesAndCopies*)
      FOR RPassNo := FIRST ( FM3CLOptions . PassNoTyp ) 
                  TO LAST ( FM3CLOptions . PassNoTyp )
      DO 
        IF RPassNo IN UnitTRef ^ . UttUnitRef ^ . UntPassNosDisAsmed
        THEN
          LPassFileFullName
            := Pathname . Join
                 ( UnitTRef ^ . UttUnitRef ^ . UntBuildDirPath
                 , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName 
                 , PassNoSuffixes [ RPassNo ] 
                 )
        ; LCopyFileFullName 
            := Pathname . Join
                 ( NIL , LPassFileFullName , FM3Globals . CopyFileSuffix ) 
        ; FM3SharedUtils . DeleteFile ( LCopyFileFullName )
        ; IF NOT RPassNo IN FM3CLOptions . PassNosToKeep  
          THEN
            FM3SharedUtils . DeleteFile ( LPassFileFullName )
          END (*IF*) 
        END (*IF*) 
      END (*FOR*) 
    END CleanPassFilesAndCopies

(*EXPORTED*)
; PROCEDURE CompileCLUnits ( PkgFileNameList : REF ARRAY OF TEXT )
  (* Compile a list of units specified on the command line. *) 

  = VAR LUnitTRef : FM3Units . UnitTRefTyp 
  ; VAR LCt : INTEGER

  ; BEGIN
      IF PkgFileNameList = NIL THEN RETURN END(*IF*)
    ; LCt := NUMBER ( PkgFileNameList ^ ) 
    ; IF LCt <= 0 THEN RETURN END(*IF*)
    ; FOR RI := 0 TO LCt - 1
      DO
        LUnitTRef := GetUnitTRefOfFileName ( PkgFileNameList ^ [ RI ] )
      ; AcquireUnit ( LUnitTRef , FM3Base . PositionNull , Urkt . UrkCL ) 
      END (*FOR*) 
    END CompileCLUnits

(*EXPORTED*)
; PROCEDURE ConvertIdentAtom
    ( FromAtom : FM3Base . AtomTyp
    ; FromUnitRef : FM3Units . UnitRefTyp 
    ; ToUnitRef : FM3Units . UnitRefTyp
    )
  : FM3Base . AtomTyp (* Could be FM3Base . AtomNull *)
  (* Return the ident atom in ToUnitRef that has the same spelling 
     that FromAtom has in FromUnitRef.  Null if anything fails.
  *) 

  = VAR LIdentChars : FM3Atom_OAChars . KeyTyp
        (* The chars are the same in both units. *) 
  ; VAR LToAtom : FM3Base . AtomTyp 

  ; BEGIN
      IF FromUnitRef ^ . UntStdTok # FM3Base . TokNull AND FromAtom < 0 
      THEN (* Standard tok <0, reserved Ident, same in every unit. *) 
        RETURN FromAtom
      END (*IF*) 
    ; IF NOT FM3Atom_OAChars . Key
               ( FromUnitRef ^ . UntIdentAtomDict
               , FromAtom
               , (*OUT*) LIdentChars
               )
      THEN RETURN FM3Base . AtomNull
      END (*IF*) 
    ; LToAtom (* Lookup the ident among the remote unit's atoms. *) 
        := FM3Atom_OAChars . LookupKey  
             ( ToUnitRef ^ . UntIdentAtomDict
             , LIdentChars 
             , FM3Base . HashINull 
             )
    ; RETURN LToAtom  
    END ConvertIdentAtom 
    
(*EXPORTED*)
; PROCEDURE ConvertAndCreateIdentAtom
    ( FromAtom : FM3Base . AtomTyp
    ; FromUnitRef : FM3Units . UnitRefTyp 
    ; ToUnitRef : FM3Units . UnitRefTyp
    )
  : FM3Base . AtomTyp (* Could be FM3Base . AtomNull *)
  (* Return the ident atom in ToUnitRef that has the same spelling 
     that FromAtom has in FromUnitRef, creating the atom in ToUnitRef
     if it does not already exist.  
  *) 

  = VAR LIdentChars : FM3Atom_OAChars . KeyTyp
        (* The chars are the same in both units. *) 
  ; VAR LToAtom : FM3Base . AtomTyp 

  ; BEGIN
      IF FromUnitRef ^ . UntStdTok # FM3Base . TokNull AND FromAtom < 0 
      THEN (* Standard tok <0, reserved Ident, same in every unit. *) 
        RETURN FromAtom
      ELSIF NOT FM3Atom_OAChars . Key
                  ( FromUnitRef ^ . UntIdentAtomDict
                  , FromAtom
                  , (*OUT*) LIdentChars
                  )
      THEN RETURN FM3Base . AtomNull
      END (*IF*) 
    ; LToAtom (* Lookup/create the ident among the to-unit's atoms. *) 
        := FM3Atom_OAChars . MakeAtom   
             ( ToUnitRef ^ . UntIdentAtomDict
             , LIdentChars 
             , FM3Base . HashINull 
             )
    ; RETURN LToAtom  
    END ConvertAndCreateIdentAtom

; VAR GNullUnit := TRUE

(*EXPORTED.*)
; PROCEDURE WriteSemFile ( UnitTRef : FM3Units . UnitTRefTyp )
  (* Create or overlay. *) 

  = VAR LUnitRef : FM3Units . UnitRefTyp
  ; VAR LSemFileFullName : TEXT
  ; VAR LSemWrT : Wr .T
  ; VAR LPickleWriter : Pickle . Writer
  ; VAR LPickle : REFANY 

  ; <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN (*WriteSemFile*)
      LUnitRef := UnitTRef ^ . UttUnitRef
    ; LSemFileFullName
        := Pathname . Join
             ( LUnitRef ^ . UntBuildDirPath 
             , LUnitRef ^ . UntSrcFileSimpleName
             , FM3Globals . SemFileSuffix
             )
    ; LSemWrT := FileWr . Open ( LSemFileFullName )  
    ; Wr . PutText
        ( LSemWrT
        , FM3SharedUtils . FilePrefixT
            ( FM3SharedGlobals . FM3FileKindSem
            , FM3SharedGlobals . FM3FileVersion0
            )
        )
    (* sem file hash and src file time are copies brought out front so a
       sem file's relevance can be checked w/o unpickling the whole thing.
    *) 

    ; LUnitRef ^ . UntSrcFileHashL := UnitTRef ^ . UttSrcFileHashL
    ; LUnitRef ^ . UntSrcFileTime := UnitTRef ^ . UttSrcFileTime
    ; UnitTRef ^ . UttHasExpImpErrors := LUnitRef ^ . UntCodeErrorCt > 0 
    ; LUnitRef ^ . UntHasExpImpErrors := UnitTRef ^ . UttHasExpImpErrors

    ; Wr . PutChar
        ( LSemWrT , VAL ( ORD ( UnitTRef ^ . UttHasInternalErrors ) , CHAR ) ) 
    ; Wr . PutChar
        ( LSemWrT , VAL ( ORD ( UnitTRef ^ . UttHasExpImpErrors ) , CHAR ) ) 
    ; FM3UnsafeUtils . WrPutLongInt ( LSemWrT , UnitTRef ^ . UttSrcFileHashL )
    ; FM3UnsafeUtils . WrPutLongInt
        ( LSemWrT
        , FM3UnsafeUtils . LongRealToLongInt ( UnitTRef ^ . UttSrcFileTime )
        ) 

(* testing: ; FM3Units . MakeUnitFieldsNull ( LUnitRef ) *)

    ; LPickleWriter
        := NEW ( Pickle . Writer , wr := LSemWrT , write16BitWidechar := FALSE )
    ; IF FM3Files . FileSuffix ( UnitTRef . UttSrcFilePath ) = Sfx . Sfxi3
      THEN LPickle := LUnitRef 
      ELSE LPickle := NIL (* The UnitTyp is needed only for an interface. *)
      END (*IF*) 
    ; LPickleWriter . write ( LPickle )   
    (* It appears one can just abandon LPickleWriter with no close actions. *) 
    ; Wr . Close ( LSemWrT )
    END WriteSemFile 

  ; PROCEDURE EmitSemFailureMsg
      ( FileName : TEXT 
      ; Reason : TEXT
      ; Position : FM3Base . tPosition
      ; ReqKind : FM3Base . UnitReqKindTyp
      )
    (* Boy, are there a lot of things that could go wrong here. *) 
    = BEGIN
(* TODO: put this in the FM3 log. *) 
        FM3Messages . ErrorArr
          ( ARRAY OF REFANY
              { "Unable to load "
              , FM3Globals . SemFileSuffix 
              , " file \"" 
              , FileName
              , "\" , requested by "
              , FM3Units . UnitReqKindTag ( ReqKind )
              , " (" 
              , Reason
              , ")."
              } 
          , Position 
          )
      END EmitSemFailureMsg
(**********************************************************************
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

  = VAR RnuIntoUnitRef : FM3Units . UnitRefTyp
  ; VAR RnuImpUnitAtomSet : IntSets . T 
  
  ; PROCEDURE RnuVisitProxy
      ( <*UNUSED*> Ss : INTEGER
      ; VAR Proxy : VarArray_Int_ExpImpProxy . ElemTyp  
      )
    (* PRE: IntoUnitTRef is on top of units stack. *)  

    = VAR LRemoteUnitTRef : FM3Units . UnitTRefTyp
    ; VAR LRemoteUnitRef : FM3Units . UnitRefTyp
    ; VAR LRemoteUnitHash : FM3Base . HashLTyp

    (* This is confusing.  "Into" refers to the just loaded, (previously
       compiled) unit doing [ex|im]porting. "Remote" refers to a
       (also previously compiled) unit that is being [ex|im]ported. "Proxy"
       refers to the into-unit's view of the remote unit.  The proxy will
       contain a now-obsolete UnitNo for the remote unit.  The file name
       in the proxy will have to be used to locate the remote unit and
       get its current UnitNo. 
    *) 

    ; BEGIN (*RnuVisitProxy*)
        LRemoteUnitTRef := GetUnitTRefOfFileName ( Proxy . EipUnitFileName )
        (*^ Same for any version or state of the [ex|im]port. *)
      (* Renumber here: *) 
      ; Proxy . EipUnitNo := LRemoteUnitTRef ^ . UttSelfUnitNo 
      ; IF LRemoteUnitTRef . UttState = Ust . UsNew
        THEN
          AcquireUnit
            ( LRemoteUnitTRef
            , Proxy . EipImportingUnitPosition
            , Proxy . EipReqKind
            )
        ; IF LRemoteUnitTRef . UttState = Ust . UsSemNotFound
          THEN
            FM3Messages . ErrorArr
              ( ARRAY OF REFANY
                  { FM3Units . UnitReqKindTag ( Proxy . EipReqKind )
                  , "ed unit \""
                  , FM3Units . UnitAtomImage
                      ( LRemoteUnitTRef ^ . UttUnitNameAtom ) 
                  , "\" is not found."
                  } 
              , Proxy . EipImportingUnitPosition
              , Ct := 0 (* Not an internal error. *) 
              )
          ; IntoUnitTRef ^ . UttHasExpImpErrors := TRUE

          ELSE (* Found it. *)
          (* Does its version match? *) 
            LRemoteUnitRef := LRemoteUnitTRef . UttUnitRef
          ; LRemoteUnitHash := LRemoteUnitTRef ^ . UttSrcFileHashL 
          ; IF LRemoteUnitHash # FM3Base . HashLNull
               AND Proxy . EipSrcFileHashL # FM3Base . HashLNull
               AND LRemoteUnitHash # Proxy . EipSrcFileHashL
            THEN
              FM3Messages . ErrorArr
                ( ARRAY OF REFANY
                    { "Version of "
                    , FM3Units. UnitReqKindTag ( Proxy . EipReqKind )
                    , "ed, previously compiled unit \""
                    , FM3Units . UnitAtomImage
                        ( LRemoteUnitTRef ^ . UttUnitNameAtom ) 
                    , "\" is incompatible."
                    , FM3Messages . NLIndent2
                    , "Expected hash = "
                    , FM3Utils . LongHexImage ( Proxy . EipSrcFileHashL ) 
                    , "; actual hash = " 
                    , FM3Utils . LongHexImage ( LRemoteUnitHash ) 
                    } 
                , Proxy . EipImportingUnitPosition
                , Ct := 0 (* Not an internal error. *) 
                )
            ; IntoUnitTRef ^ . UttHasExpImpErrors := TRUE 
            ; LRemoteUnitTRef . UttState := Ust . UsSemBadVersion

(*MAYBE: /\ Also do the above check on EipSrcFileTime? *) 

            ELSE (* It's the expected version.*)
              IF LRemoteUnitTRef ^ . UttHasExpImpErrors
                 OR LRemoteUnitRef ^ . UntCodeErrorCt > 0
              THEN
                FM3Messages . ErrorArr
                  ( ARRAY OF REFANY
                      { FM3Units. UnitReqKindTag ( Proxy . EipReqKind )
                      , "ed unit \""
                      , FM3Units . UnitAtomImage
                          ( LRemoteUnitTRef ^ . UttUnitNameAtom ) 
                      , "\" has errors."
                      } 
                  , Proxy . EipImportingUnitPosition
                  , Ct := 0 (* Not an internal error of IntoUnitTRef . *) 
                  )
              ; IntoUnitTRef ^ . UttHasExpImpErrors := TRUE
              (* No contribution to UntCodeErrorCt. *) 
              ; LRemoteUnitTRef . UttState := Ust . UsSemLoaded
              ELSE (* This proxy is OK.*)
                LRemoteUnitTRef . UttState := Ust . UsSemLoaded
              END (*IF*) 
            END (*IF*) 
          END (*IF*) 
        END (*IF*) 
      END RnuVisitProxy

  ; VAR LExpImpMap : VarArray_Int_ExpImpProxy . T
                           (* /\ Unit nos. *) 

  ; BEGIN (*RenumberLoadedUnitExpImps*)
      IF IntoUnitTRef = NIL THEN RETURN TRUE END (*IF*)
    ; RnuIntoUnitRef := IntoUnitTRef ^ . UttUnitRef
    ; IF RnuIntoUnitRef = NIL THEN RETURN TRUE END (*IF*)
    ; LExpImpMap := RnuIntoUnitRef ^ . UntExpImpMap 
    ; IF LExpImpMap = NIL THEN RETURN TRUE END (*IF*)
    ; RnuImpUnitAtomSet := IntSets . Empty ( ) (* Name atoms of units done. *) 
    ; FM3Units . PushUnitT ( IntoUnitTRef ) (* In case any Message*. *) 
    ; VarArray_Int_ExpImpProxy . ForAllTouchedInRange
        ( LExpImpMap , Do := RnuVisitProxy )
    ; IF IntoUnitTRef . UttHasExpImpErrors
      THEN
        FM3Messages . ErrorArr
          ( ARRAY OF REFANY
              { "Not loading \""
              , RnuIntoUnitRef ^ . UntSrcFileSimpleName  
              , "\", " 
              , FM3Messages . NLIndent2 
              , "because it "
              , FM3Units . UnitReqKindImage ( IntoReqKind )
              , "s an interface with errors."
              }
          , IntoReqPosition
          , Ct := 0 (* Don't propagate to all transitive [ex|im]porters. *) 
          )
      ; RETURN FALSE 
      END (*IF*) 
    ; RnuImpUnitAtomSet := NIL
    ; EVAL FM3Units . PopUnitT ( )
    ; FM3Messages . InfoArr
        ( ARRAY OF REFANY
            { "Loaded earlier-compiled file \""
            , RnuIntoUnitRef ^ . UntSrcFileSimpleName
            , "\""
            } 
        )
    ; RETURN TRUE 
    END RenumberLoadedUnitExpImps
************************************************************************)
; PROCEDURE EnsureBuildDirExists
    ( UnitTRef : FM3Units . UnitTRefTyp ; ReqPosition : FM3Base . tPosition )
    (* PRE: UnitTRef ^ . UttUnitRef # NIL. *) 

  = VAR LBuildDirPath : TEXT

  ; BEGIN (*EnsureBuildDirExists*)
      LBuildDirPath
        := Pathname . Join
             ( FM3CLOptions . PkgDirName , FM3Globals . BuildDirName , NIL )
    ; TRY
(* FIXME: something goes here. *) 

      EXCEPT
      | OSError . E ( EAtoms ) 
      => IF EAtoms . tail = NIL
            AND EAtoms . head # NIL
            AND Atom . ToText ( EAtoms . head ) # NIL
            AND Text . Equal ( Atom . ToText ( EAtoms . head ) , "errno=17" )
(* TODO: There has to be a more graceful (and almost OS-independent) way to
         detect this, but it looks like libm3 is letting us down here.
*) 
         THEN (* The directory already exists. We expect this sometimes. *)
           EVAL EAtoms (* Debug. *)  
         ELSE
           FM3Messages . ErrorArr
             ( ARRAY OF REFANY 
                 { "Exception trying to create build directory \"" 
                 , LBuildDirPath  
                 , "\": "
                 , FM3Messages . AtomListToOSError ( EAtoms )  
                 , FM3Messages . NLIndent 
                 , "Forging ahead, assuming it already exists." 
                 }
             , ReqPosition
             ) 
         END (*IF*)
      END (*EXCEPT*) 
    ; UnitTRef ^ . UttUnitRef ^ . UntBuildDirPath := LBuildDirPath 
    END EnsureBuildDirExists

; PROCEDURE CompileOpenSrcFile
    ( UnitTRef : FM3Units . UnitTRefTyp
   (* ^PRE: non-NIL and has at least the fields set byu GetnitTRefOfFileName. *) 
    ; SrcFileT : File . T
   (* ^PRE: This is open for read. *) 
    ; StdTok : FM3SrcToks . TokTyp 
    ; ReqPosition : FM3Base . tPosition
    )

  = VAR LUnitRef : FM3Units . UnitRefTyp
  ; VAR LUniRdT : UniRd . T
  ; VAR LUnitLogSimpleName : TEXT
  ; VAR LSrcDirName : TEXT 
  ; VAR LUnitLogFullName : TEXT
  
  ; <* FATAL Wr . Failure , Thread . Alerted *>
    BEGIN (*CompileOpenSrcFile*)
      LUnitRef := FM3Units . NewUnitRef ( ) 
    ; UnitTRef ^ . UttUnitRef := LUnitRef 
    ; LUnitRef ^ . UntSrcFilePath := UnitTRef ^ . UttSrcFilePath
    ; LUnitRef ^ . UntSrcFileSimpleName
        := Pathname . Last ( UnitTRef ^ . UttSrcFilePath )
    ; LUnitRef ^. UntSrcFileTime := SrcFileT . status ( ) . modificationTime
    ; LUnitRef ^ . UntStdTok := StdTok 
    ; LUniRdT := FM3Files . OpenUniRd ( SrcFileT )
    ; UnitTRef ^ . UttSrcUniRdT := LUniRdT 
    ; IF LUniRdT = NIL
      THEN
        (* Message was already emitted. *) 
        UnitTRef ^ . UttState := Ust . UsSemNotOpened
      ; RETURN 
      END (*IF*)

    (* Create the unit log output file. A pure text file. *)
    ; LSrcDirName := Pathname . Join
        ( FM3CLOptions . PkgDirAbsName , FM3Globals . SrcDirName ) 
    ; LUnitLogFullName
        := Pathname . Join
             ( LSrcDirName 
             , Pathname . Last ( UnitTRef ^ . UttSrcFilePath ) 
             , FM3Globals . UnitLogSuffix 
             )
    ; IF FM3CLToks . CltUnitLog IN FM3CLOptions . OptionTokSet
      THEN 
        TRY UnitTRef ^ . UttLogWrT := FileWr . Open ( LUnitLogFullName ) 
        EXCEPT
        | OSError . E ( EAtoms )
        => (* Couldn't create a unit log, so have to use Stdio. *) 
           <*FATAL Thread . Alerted , Wr . Failure *>
           BEGIN
             Wr . PutText ( Stdio . stderr , "Unable to open unit log file " ) 
           ; Wr . PutText ( Stdio . stderr , LUnitLogSimpleName ) 
           ; Wr . PutText ( Stdio . stderr , ": " ) 
           ; Wr . PutText
               ( Stdio . stderr , FM3Messages . AtomListToOSError ( EAtoms ) ) 
           ; Wr . PutText ( Stdio . stderr , FM3Messages . NLIndent ) 
           ; Wr . PutText ( Stdio . stderr , "Will proceed without it." ) 
           ; Wr . PutText ( Stdio . stderr , Wr . EOL ) 
           ; Wr . Flush ( Stdio . stderr )
           END (*Block.*) 
        ; TRY FM3SharedUtils . DeleteFile ( LUnitLogFullName ) (* Leftover? *)
          EXCEPT ELSE
          END (*EXCEPT*) 
        ; UnitTRef ^ . UttLogWrT := NIL
        END (*EXCEPT*)
      (* Create was successful. *) 
      ; FM3Messages . SetUnitLog ( UnitTRef ^ . UttLogWrT )
      ELSE (* Remove any leftover unit log file. *) 
        TRY FM3SharedUtils . DeleteFile ( LUnitLogFullName ) (* Leftover? *) 
        EXCEPT ELSE
        END (*EXCEPT*) 
      ; UnitTRef ^ . UttLogWrT := NIL
      END (*IF*)

    ; EnsureBuildDirExists ( UnitTRef , ReqPosition ) 

    ; FM3Units . PushUnitT ( UnitTRef )
    ; FM3Units . CacheTopUnitValues ( )

    ; UnitTRef ^ . UttState := Ust . UsExporting
(*TODO ^ What is the right value here for cl and import units. *) 
    ; FM3Messages . FM3LogArr
        ( ARRAY OF REFANY
            { "Getting dependencies of "
            , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName
            , " ..."
            }
        )
    ; FM3Pass1 . RunPass1 ( )
    ; IF UnitTRef ^ . UttUnitRef ^ . UntParseResult <= 0
      THEN FM3Pass2 . RunPass2 ( )
      END (*IF*) 

    ; CleanPassFilesAndCopies ( UnitTRef ) 
    ; FM3Messages . FM3LogArr
        ( ARRAY OF REFANY
            { "... finished compiling "
            , UnitTRef ^ . UttUnitRef ^ . UntSrcFileSimpleName , "."
            }
        )
    ; Wr . Close ( UnitTRef ^ . UttLogWrT ) 

    ; <* ASSERT FM3Units . UnitTStackTopRef = UnitTRef *>
      FM3Files . CloseUniRd ( UnitTRef ^ . UttSrcUniRdT )
    ; UnitTRef ^ . UttSrcUniRdT := NIL 
    ; WriteSemFile ( UnitTRef ) 
    ; EVAL FM3Units . PopUnitT ( ) 
    ; FM3Messages . SetUnitLog ( UnitTRef ^ . UttLogWrT )
      (* bsck to the previous, now current unit. *) 
    ; FM3Units . CacheTopUnitValues ( ) 
    ; UnitTRef . UttState := Ust . UsCompiled
    END CompileOpenSrcFile

(**********************************************************************
; PROCEDURE UnitStateText ( UnitTState : FM3Units . UnitStateTyp ) : TEXT 

  = BEGIN (*UnitStateText*)
      CASE UnitTState OF
      | Ust . UsNull => RETURN "null" 
      | Ust . UsNew => RETURN "new" 
      | Ust . UsSemNotFound => RETURN "not found"
      | Ust . UsSemNotOpened => RETURN "open failed"
      | Ust . UsSemBadHeader => RETURN "bad FM3 header"
      | Ust . UsSemBadPickle => RETURN "no pickle"
      | Ust . UsSemBadVersion => RETURN "version mismatch"
      | Ust . UsSemLoaded => RETURN "loaded"
      | Ust . UsExporting => RETURN "exporting"
      | Ust . UsImporting => RETURN "importing"
      | Ust . UsCompiling => RETURN "compiling"
      | Ust . UsCompiled => RETURN "compiled"
      ELSE RETURN ""
      END (*CASE*) 
    END UnitStateText
=====================================================================*)

(*EXPORTED.*)
; PROCEDURE AcquireUnit
    ( UnitTRef : FM3Units . UnitTRefTyp
    ; ReqPosition : FM3Base . tPosition
    ; ReqKind : FM3Base . UnitReqKindTyp 
    )
  (* Try 1) Already loaded sem file from compile package directory.
         2) Load Usable sem file from compile package directory.
         3) Compile source file from compile package directory.
         4) Already loaded sem file from an [ex|im]port directory.
         5) Load  usable sem file from an [ex|im]port directory.
     Omit steps 1..3 when not command-line requested. 
  *) 
    
  = VAR AcqSrcFileSimpleName : TEXT
  ; VAR AcqPkgDirName : TEXT
  ; VAR AcqSemFileT : File . T 
  ; VAR AcqFileRdT : FileRd .T
  ; VAR AcqPickleRd : Pickle . Reader

  ; PROCEDURE AcqEmitSemFileError ( )
      : BOOLEAN  (* UnitTRef ^ has a semfile failure state.  Message emitted. *)
    (* Only reports cases that UnitTRef had no usable sem file. *) 

    = VAR LReason : TEXT

    ; BEGIN (*AcqEmitSemFileError*)
        CASE UnitTRef ^. UttState OF
        | Ust . UsSemNotFound => LReason := "not found"
        | Ust . UsSemNotOpened => LReason := "open failed"
        | Ust . UsSemBadHeader => LReason := "bad FM3 header"
        | Ust . UsSemBadPickle => LReason := "no pickle"
        | Ust . UsSemBadVersion => LReason := "version mismatch"
        ELSE RETURN FALSE
        END (*CASE*) 
      ; FM3Messages . FM3LogArrUnit
          ( ARRAY OF REFANY
              { FM3Units . UnitReqKindTag ( ReqKind )
              , "ed File \"" 
              , Pathname . Last ( UnitTRef ^ . UttSrcFilePath ) 
              , "\", "
              , LReason 
              }
          , ReqPosition
          )
          ; RETURN TRUE 
      END AcqEmitSemFileError

  ; PROCEDURE AcqEmitNoFileError ( )

    = VAR LCLTag : TEXT := NIL
    ; VAR LLibTag : TEXT := NIL
    ; VAR LLibListTag : TEXT := NIL

    ; BEGIN (*AcqEmitNoFileError*)
        IF ReqKind = Urkt . UrkCL
        THEN LCLTag := "source or "
        ELSE
          LLibTag := " or library directories"
        ; LLibListTag := ExpImpPkgListImageOnce ( )
        END (*IF*) 
      ; FM3Messages . FM3LogArr
          ( ARRAY OF REFANY
              { "No "
              , LCLTag
              , "usable compiled file found for "
              , FM3Units . UnitReqKindTag ( ReqKind ) 
              , "ed unit"
              , FM3Messages . NLIndent2
              , "\""
              , AcqSrcFileSimpleName
              , "\" in package directory"
              , LLibTag
              , "."
              , LLibListTag 
              } 
          )
    END AcqEmitNoFileError

  ; PROCEDURE AcqFindAndOpenSemFile 
      ( READONLY DirList : ARRAY OF TEXT ; SemFileSimpleName : TEXT )
    (* PRE UnitTRef # NIL and UnitTRef ^ . UttState # UsNull. *)
    (* POST: UnitTRef ^ . UttState
             IN { UsSemNotFound, UsSemNotOpened,UsSemBadHeader, UsSemHeadRead }.
             IFF UsHeadRead
             THEN AcqSemFileT, AcqFileRdT is Non-NIL and open.
                  UttSrcFileHashL and UttSrcFileTime have been read into..
             ELSE UttState gives kind of failure.  AcqSemFileT and AcqFileRdT
                  are closed and NIL. 
    *) 
    
    = VAR LSemPkgDirName : TEXT
    ; VAR LChars8 : ARRAY [ 0 .. 7 ] OF CHAR (* Annoying to have to do this. *)  
    ; VAR LBytes8 : FM3UnsafeUtils . Bytes8Typ  
    ; VAR LKind : FM3SharedGlobals . FileKindTyp
    ; VAR LVersion : FM3SharedGlobals . FileVersionTyp 
    ; VAR LPrefixIsOK : BOOLEAN

    ; BEGIN (*AcqFindAndOpenSemFile*)
        AcqSemFileT := NIL
      ; AcqFileRdT := NIL
      ; UnitTRef ^ . UttSrcFileHashL := FM3Base . HashLNull
      ; UnitTRef ^ . UttSrcFileTime := FIRST ( Time . T )
      
      ; IF NOT FM3Files . FindAndOpenRdFileT
                 ( DirList 
                 , FM3Globals . BuildDirName 
                 , SemFileSimpleName
                 , (*OUT*) LSemPkgDirName (* Not needed. *) 
                 , (*OUT*) AcqSemFileT  
                 )
        THEN
          AcqSemFileT := NIL (*GC?*) 
        ; UnitTRef ^ . UttState := Ust . UsSemNotFound 
        ; RETURN 
        END (*IF*)

      ; AcqFileRdT := NEW ( FileRd . T ) 
      ; TRY EVAL AcqFileRdT . init ( AcqSemFileT )
        EXCEPT ELSE
          AcqCloseAfterLoad ( ) 
        ; UnitTRef ^ . UttState := Ust . UsSemNotOpened
        ; RETURN 
        END (*EXCEPT*)

      ; FM3SharedUtils . ReadPrefixR
          ( AcqFileRdT
          , (*OUT*) LKind  
          , (*OUT*) LVersion 
          , (*OUT*) LPrefixIsOK 
          )
      ; TRY
          FM3SharedUtils . CheckPrefix
           ( LPrefixIsOK
           , ActualFileKind := LKind
           , ExpectedFileKind := FM3SharedGlobals . FM3FileKindSem
           , ActualFileVersion := LVersion
           , ExpectedFileVersion := FM3SharedGlobals . FM3FileVersion0
           , FileTag := "Compiled ." & FM3Globals . SemFileSuffix & " file " 
           , FileName := AcqSrcFileSimpleName 
           )
        EXCEPT FM3SharedUtils . FatalError ( Msg ) 
        =>  AcqCloseAfterLoad ( ) 
          ; UnitTRef ^ . UttState := Ust . UsSemBadHeader
          ; RETURN 
        END (*EXCEPT*)

      (* UttSrcFileHashL and UttSrcFileTime are brought out front of the pickle,
         so a sem file's relevence can be checked w/o unpickling it all. Can't
         use Pickles for scalars. 
      *)
      ; TRY
          UnitTRef ^ . UttHasInternalErrors
            := VAL ( ORD ( Rd . GetChar ( AcqFileRdT ) ) , BOOLEAN )  
        ; UnitTRef ^ . UttHasExpImpErrors
            := VAL ( ORD ( Rd . GetChar ( AcqFileRdT ) ) , BOOLEAN )  
        ; UnitTRef ^ . UttSrcFileHashL
            := FM3UnsafeUtils . RdGetLongInt ( AcqFileRdT ) 
        ; UnitTRef ^ . UttSrcFileTime
            := FM3UnsafeUtils. LongIntToLongReal
                 ( FM3UnsafeUtils . RdGetLongInt ( AcqFileRdT ) ) 
        EXCEPT
          Thread . Alerted => (*ignore*)
        | Rd . Failure ( EMsg )
          =>  AcqCloseAfterLoad ( ) 
            ; UnitTRef ^ . UttState := Ust . UsSemBadPickle
            ; RETURN 
        END (*EXCEPT*) 
      ; UnitTRef ^ . UttState := Ust . UsSemHeadRead
      END AcqFindAndOpenSemFile

  ; PROCEDURE AcqReadSemFileRemainder ( ) : BOOLEAN (* Success. *)
    (* PRE: UnitTRef ^ . UttState := Ust . UsSemHeadRead. *)
    (* POST: UnitTRef ^ . UttState IN { UsSemBadPickle, UsSemLoaded }. *) 

    (* Read the UnitTyp pickle and connect it to the UnitTTyp. *) 

    = VAR LRefany : REFANY
    ; VAR LResult : BOOLEAN 

    ; BEGIN (*AcqReadSemFileRemainder*)
        AcqPickleRd := NEW ( Pickle . Reader , rd := AcqFileRdT )  
      ; TRY LRefany := AcqPickleRd . read ( ) 
        EXCEPT ELSE
          UnitTRef ^ . UttState := Ust . UsSemBadPickle
        ; LResult := FALSE 
        END (*EXCEPT*) 
      ; TYPECASE LRefany OF
        | NULL
        =>  UnitTRef ^ . UttState := Ust . UsSemBadPickle 
          ; LResult := FALSE 

        | FM3Units . UnitRefTyp ( TUnitRef )
        =>  UnitTRef ^ . UttUnitRef := TUnitRef
          ; IF TUnitRef ^ . UntSrcFileTime # UnitTRef ^ . UttSrcFileTime  
            THEN <* ASSERT FALSE , "Mismatched source file times." *> 
            END (*IF*) 
          ; UnitTRef ^ . UttState := Ust . UsSemLoaded 
          ; LResult := TRUE 

        ELSE
          UnitTRef ^ . UttState := Ust . UsSemBadPickle
        ; LResult := FALSE 
        END (*TYPECASE*)
      ; AcqCloseAfterLoad ( )             
      ; RETURN LResult  
      END AcqReadSemFileRemainder

  ; PROCEDURE AcqCloseAfterLoad ( )

  = BEGIN (*AcgCloseAfterLoad *) 
      IF AcqFileRdT # NIL
      THEN
        TRY Rd . Close ( AcqFileRdT ) EXCEPT ELSE END (*EXCEPT*) 
      ; AcqFileRdT := NIL (*GC?*)
      END (*IF*)
    ; IF AcqSemFileT # NIL
      THEN 
        TRY AcqSemFileT . close ( ) EXCEPT ELSE END (*EXCEPT*) 
      ; AcqSemFileT := NIL (*GC?*) 
      END (*IF*)
    END AcqCloseAfterLoad

  ; VAR LSemFileSimpleName : TEXT
  ; VAR LSrcPkgDirName : TEXT
  ; VAR LSemPkgDirName : TEXT
  ; VAR LSrcFileTime : Time . T
  ; VAR LSrcFileT : File . T 
  ; VAR LStdTok : FM3SrcToks . TokTyp
  
  ; BEGIN (*AcquireUnit*)
      IF UnitTRef = NIL THEN RETURN END (*IF*) 
    ; CASE UnitTRef ^ . UttState OF
      | Ust . UsNull
      , Ust . UsSemNotFound
      , Ust . UsSemNotOpened
      , Ust . UsSemBadHeader
      , Ust . UsSemBadPickle
      , Ust . UsSemBadVersion 
      => (* Previously handled. Nothing more can be done. *)
      
      | Ust . UsCompiled (* Already compiled in this run. *) 
      , Ust . UsSemLoaded
        (* Loaded in this run and either need not or cannot be recompiled. *) 
      =>  (* Nothing needs to be done. *)

      | Ust . UsExporting 
      , Ust . UsImporting 
      , Ust . UsCompiling
      =>  (* Shouldn't happen.. *)
          (* Do we even need these states? *)
          <* ASSERT FALSE , "AcquireUnit during its own compiling." *> 
(*FIXME: What to do? *) 
      
      | Ust . UsNew (* Need to get something from src or sem file. *)
      =>  (* Look for a possible source file in compile pkg dir. *)
          LSrcFileT := NIL
        ; LSrcFileTime := FIRST ( Time . T )
        ; LSrcPkgDirName := NIL
        
        ; AcqSrcFileSimpleName := Pathname . Last ( UnitTRef ^ . UttSrcFilePath )
        ; LStdTok := StdUnitTok ( AcqSrcFileSimpleName )
        ; IF LStdTok = FM3Base . TokNull  
          THEN AcqPkgDirName := FM3CLOptions . PkgDirName
          ELSE AcqPkgDirName := FM3CLOptions . ResourceDirName
          END (*IF*)
        ; IF FM3Files . FindAndOpenRdFileT
               ( ARRAY OF TEXT { AcqPkgDirName }
               , FM3Globals . SrcDirName 
               , AcqSrcFileSimpleName
               , (*OUT*) LSrcPkgDirName 
               , (*OUT*) LSrcFileT
               )
          THEN LSrcFileTime := LSrcFileT . status ( ) . modificationTime 
          END (*IF*)

        ; IF LSrcFileT # NIL
             AND FM3CLToks . CltForceCompile IN FM3CLOptions . OptionTokSet
          THEN
            CompileOpenSrcFile ( UnitTRef , LSrcFileT , LStdTok , ReqPosition )
          
          ELSE (* Look for a compiled file in the compile package. *) 
            LSemPkgDirName := NIL
          ; AcqSemFileT := NIL
          ; AcqFileRdT := NIL
          ; AcqPickleRd := NIL 
          ; LSemFileSimpleName
              := Pathname . Join
                   ( NIL , AcqSrcFileSimpleName , FM3Globals . SemFileSuffix )
          ; AcqFindAndOpenSemFile
              ( ARRAY OF TEXT { AcqPkgDirName } , LSemFileSimpleName )

          ; IF LSrcFileT # NIL 
            THEN
              CASE UnitTRef ^. UttState OF
              | Ust . UsSemNotFound
              , Ust . UsSemNotOpened 
              , Ust . UsSemBadHeader 
              => CompileOpenSrcFile
                   ( UnitTRef , LSrcFileT , LStdTok , ReqPosition )

              | Ust . UsSemHeadRead
              =>  IF LSrcFileTime = FIRST ( Time . T )
                     OR UnitTRef ^ . UttSrcFileTime = FIRST ( Time . T ) 
                     OR LSrcFileTime > UnitTRef ^ . UttSrcFileTime
                       (* /\ Candidate sem file file is outdated. *) 
                  THEN CompileOpenSrcFile
                         ( UnitTRef , LSrcFileT , LStdTok , ReqPosition )
(* DECIDE: We don't know the source hash W/O compiling it> *) 
                  ELSE
                    EVAL AcqReadSemFileRemainder ( )
                  ; IF UnitTRef ^ . UttState = Ust . UsSemBadPickle 
                    THEN CompileOpenSrcFile
                           ( UnitTRef , LSrcFileT , LStdTok , ReqPosition )
                    ELSE (* Load success. *)
                      IF UnitTRef ^. UttState # Ust . UsSemLoaded
                      THEN <* ASSERT FALSE , "Sem file not loaded. " *>
                      END (*IF*) 
                    ; EVAL FM3ExpImp . RenumberLoadedUnitExpImps
                             ( UnitTRef , ReqPosition , ReqKind )
                    END (*IF*)
                  END (*IF*) 
                ; AcqCloseAfterLoad ( )
              END (*CASE*) 
            ELSE  (* No source file. *)

              CASE UnitTRef ^. UttState OF
              | Ust . UsSemNotOpened 
              , Ust . UsSemBadHeader
              => EVAL AcqEmitSemFileError ( ) 

              | Ust . UsSemHeadRead
              =>  EVAL AcqReadSemFileRemainder ( )
                ; IF UnitTRef ^ . UttState = Ust . UsSemBadPickle 
                  THEN
                    EVAL AcqEmitSemFileError ( )
                  ; AcqEmitNoFileError ( ) 

                  ELSE (* Load success. *)
                    IF UnitTRef ^. UttState # Ust . UsSemLoaded
                    THEN <* ASSERT FALSE , "Sem file not loaded. " *>
                    END (*IF*) 

                  ; EVAL FM3ExpImp . RenumberLoadedUnitExpImps
                           ( UnitTRef , ReqPosition , ReqKind )
                  ; AcqCloseAfterLoad ( )
                  END (*IF*)
                  
              | Ust . UsSemNotFound 
              =>  IF ReqKind = Urkt . UrkCL
                  THEN (* Out of options. *)
                    AcqEmitNoFileError ( )
                    
                  ELSE (* Now look in lib dirs. *)
                    AcqFindAndOpenSemFile
                      ( FM3CLOptions . ImportPkgDirList ^ , LSemFileSimpleName )
                  ; CASE UnitTRef ^ . UttState OF
                    | Ust . UsSemNotFound
                    =>  AcqEmitNoFileError ( )

                    | Ust . UsSemLoaded
                     => (* already have it. *)

                    | Ust . UsSemHeadRead
                    => (* Finish loading compiled file. *)  
                        EVAL AcqReadSemFileRemainder ( )
                      ; IF UnitTRef ^. UttState = Ust . UsSemBadPickle
                        THEN
                          EVAL AcqEmitSemFileError ( ) 
                        ; AcqEmitNoFileError ( ) 
                        ELSE 
                          IF UnitTRef ^. UttState # Ust . UsSemLoaded
                          THEN <* ASSERT FALSE , "Sem file not loaded. " *>
                          END (*IF*) 
                        ; EVAL FM3ExpImp . RenumberLoadedUnitExpImps
                                 ( UnitTRef , ReqPosition , ReqKind )
                        ; UnitTRef ^ . UttState := Ust . UsSemLoaded
                        END 
                      ; AcqCloseAfterLoad ( ) 
                    END (*CASE*) 
                  END (*IF*)
              END (*CASE*)
            END (*IF*) 
          END (*IF*) 
      END (*CASE*) 
    END AcquireUnit

; BEGIN
    GExpImpPkgListIsShown := FALSE 
  ; InitStdUnitNames ( )
  END FM3Compile
.
