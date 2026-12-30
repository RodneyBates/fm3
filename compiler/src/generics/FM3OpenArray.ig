
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2023..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

GENERIC INTERFACE FM3OpenArray ( Elem ) 

(* Elem declares :
     . T, A type that has built-in "<" and ">" defined on it. 
     . HashI, a hash function returning Word.T.
*) 

; IMPORT FM3Base 

; TYPE T = REF ARRAY OF Elem . T 

; CONST Brand = "FM3OpenArray0.3" & Elem . Brand 

; PROCEDURE HashI ( Key : T ) : FM3Base . HashITyp 
; CONST Hash  = HashI
    (* ^So usable in instantiations alongside, e.g. Char.i3. *) 

; PROCEDURE Compare ( READONLY Left , Right : T ) : FM3Base . CompareTyp

; TYPE Junk = CHAR 

; END FM3OpenArray 
.

