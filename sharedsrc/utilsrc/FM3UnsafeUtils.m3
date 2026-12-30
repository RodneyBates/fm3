
(* -----------------------------------------------------------------------1- *)
(* This file is part of the FM3 Modula-3 compiler.                           *)
(* Copyright 2024..2027  Rodney M. Bates.                                    *)
(* rodney.m.bates@acm.org                                                    *)
(* Licensed under the MIT License.                                           *)
(* -----------------------------------------------------------------------2- *)

UNSAFE MODULE FM3UnsafeUtils

; IMPORT Atom 
; IMPORT AtomList 
; IMPORT Rd 

; IMPORT Compiler

(* This should work for any of the three floating-point types being
   either 32-bit or 64-bit.
*) 

; CONST IsBE = Compiler . ThisEndian = Compiler . ENDIAN . BIG 

; CONST RealLen = BYTESIZE ( REAL ) 
; CONST LongLen = BYTESIZE ( LONGREAL ) 
; CONST ExtLen = BYTESIZE ( EXTENDED ) 
; CONST AddrLen = BYTESIZE ( ADDRESS ) 

; CONST RealSkip = 4 * ORD ( RealLen < 8 AND IsBE ) 
; CONST LongSkip = 4 * ORD ( LongLen < 8 AND IsBE ) 
; CONST ExtSkip = 4 * ORD ( ExtLen < 8 AND IsBE )
; CONST AddrSkip = 4 * ORD ( AddrLen < 8 AND IsBE )


(*EXPORTED:*)
; PROCEDURE AddrToLongInt  ( Arg : ADDRESS ) : LONGINT

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := 0L  
    ; LOOPHOLE ( ADR ( LBuffer [ LongSkip ] ) , UNTRACED REF ADDRESS ) ^ := Arg 
    ; RETURN LOOPHOLE ( LBuffer , LONGINT ) 
    END AddrToLongInt 

(*EXPORTED:*)
; PROCEDURE RefanyToLongInt  ( Arg : REFANY ) : LONGINT

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := 0L  
    ; LOOPHOLE ( ADR ( LBuffer [ LongSkip ] ) , UNTRACED REF REFANY ) ^ := Arg 
    ; RETURN LOOPHOLE ( LBuffer , LONGINT ) 
    END RefanyToLongInt 

(*EXPORTED:*)
; PROCEDURE RealToLongInt  ( Arg : REAL ) : LONGINT

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := 0L
    ; LOOPHOLE ( ADR ( LBuffer [ RealSkip ] ) , UNTRACED REF REAL ) ^ := Arg 
    ; RETURN LOOPHOLE ( LBuffer , LONGINT ) 
    END RealToLongInt 

(*EXPORTED:*)
; PROCEDURE LongRealToLongInt  ( Arg : LONGREAL ) : LONGINT

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := 0L  
    ; LOOPHOLE ( ADR ( LBuffer [ LongSkip ] ) , UNTRACED REF LONGREAL ) ^ := Arg 
    ; RETURN LOOPHOLE ( LBuffer , LONGINT ) 
    END LongRealToLongInt 

(*EXPORTED:*)
; PROCEDURE ExtendedToLongInt  ( Arg : EXTENDED ) : LONGINT

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := 0L  
    ; LOOPHOLE ( ADR ( LBuffer [ ExtSkip ] ) , UNTRACED REF EXTENDED ) ^ := Arg 
    ; RETURN LOOPHOLE ( LBuffer , LONGINT ) 
    END ExtendedToLongInt 

(*EXPORTED:*)
; PROCEDURE LongIntToAddr  ( Arg : LONGINT ) : ADDRESS

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := Arg 
    ; RETURN LOOPHOLE ( ADR ( LBuffer [ AddrSkip ] ) , UNTRACED REF ADDRESS ) ^   
    END LongIntToAddr

(*EXPORTED:*)
; PROCEDURE LongIntToRefany  ( Arg : LONGINT ) : REFANY

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := Arg 
    ; RETURN LOOPHOLE ( ADR ( LBuffer [ AddrSkip ] ) , UNTRACED REF REFANY ) ^   
    END LongIntToRefany 

(*EXPORTED:*)
; PROCEDURE LongIntToReal  ( Arg : LONGINT ) : REAL

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := Arg 
    ; RETURN LOOPHOLE ( ADR ( LBuffer [ RealSkip ] ) , UNTRACED REF REAL ) ^   
    END LongIntToReal 

(*EXPORTED:*)
; PROCEDURE LongIntToLongReal  ( Arg : LONGINT ) : LONGREAL 

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := Arg 
    ; RETURN
        LOOPHOLE ( ADR ( LBuffer [ LongSkip ] ) , UNTRACED REF LONGREAL ) ^ 
    END LongIntToLongReal
    
(*EXPORTED:*)
; PROCEDURE LongIntToExtended  ( Arg : LONGINT ) : EXTENDED 

  = VAR LBuffer : ARRAY [ 0 .. 7 ] OF CHAR

  ; BEGIN
      LOOPHOLE ( LBuffer , LONGINT ) := Arg 
    ; RETURN
        LOOPHOLE ( ADR ( LBuffer [ ExtSkip ] ) , UNTRACED REF EXTENDED ) ^ 
    END LongIntToExtended 

(*EXPORTED:*)
; PROCEDURE Bytes8ToLongInt
    ( VALUE (* This should 8-byte-align Arg. *) Arg : Bytes8Typ ) : LONGINT

  = VAR LBuffer : LONGINT 

  ; BEGIN
      LBuffer := LOOPHOLE ( Arg , LONGINT )  
    ; RETURN LBuffer  
    END Bytes8ToLongInt

; TYPE Chars8 = ARRAY [ 0 .. 7 ] OF CHAR 

(*EXPORTED.*)
; PROCEDURE RdGetLongInt ( RdT : Rd . T  ) : LONGINT 

  = VAR LResult : LONGINT 
  ; VAR LCharCt : CARDINAL
 
  ; BEGIN (*RdGetLongInt*)
      LCharCt := Rd . GetSub ( RdT , LOOPHOLE ( LResult , Chars8 ) ) 
    ; IF LCharCt # 8
      THEN RAISE Rd . Failure
                   ( AtomList . List1 
                       ( Atom . FromText ( "Wrong char count" ) ) 
                   )
      END (*IF*) 
    ; RETURN LResult 
    END RdGetLongInt

(*EXPORTED.*)
; PROCEDURE RdGetLongReal ( RdT : Rd . T  ) : LONGREAL 

  = VAR LResult : LONGREAL 
  ; VAR LCharCt : CARDINAL

  ; BEGIN (*RdGetLongReal*)
      LCharCt := Rd . GetSub ( RdT , LOOPHOLE ( LResult , Chars8 ) )
    ; IF LCharCt # 8
      THEN RAISE Rd . Failure
                   ( AtomList . List1
                       ( Atom . FromText ( "Wrong char count" ) )
                   )
      END (*IF*) 
    ; RETURN LResult 
    END RdGetLongReal 

(*EXPORTED:*)
; PROCEDURE LongIntToBytes8 ( Arg : LONGINT ) : Bytes8Typ

  = VAR LBuffer : Bytes8Typ

  ; BEGIN
      LBuffer := LOOPHOLE ( Arg , Bytes8Typ )  
    ; RETURN LBuffer  
    END LongIntToBytes8 

(*EXPORTED:*)
; PROCEDURE Bytes8ToLongReal
    ( VALUE (* This should 8-byte-align Arg. *) Arg : Bytes8Typ ) : LONGREAL

  = VAR LBuffer : LONGREAL 

  ; BEGIN
      LBuffer := LOOPHOLE ( Arg , LONGREAL )  
    ; RETURN LBuffer  
    END Bytes8ToLongReal 

(*EXPORTED:*)
; PROCEDURE LongRealToBytes8 ( Arg : LONGREAL ) : Bytes8Typ

  = VAR LBuffer : Bytes8Typ

  ; BEGIN
      LBuffer := LOOPHOLE ( Arg , Bytes8Typ )  
    ; RETURN LBuffer  
    END LongRealToBytes8 

; BEGIN
    <* ASSERT RealLen = 4 OR RealLen = 8 *> 
    <* ASSERT LongLen = 4 OR LongLen = 8 *> 
    <* ASSERT ExtLen = 4 OR ExtLen = 8 *> 
  END FM3UnsafeUtils 
.

