--
--  Copyright (C) 2014-2025, AdaCore
--  SPDX-License-Identifier: Apache-2.0
--

with Ada.Containers;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Strings.UTF_Encoding;
with Ada.Strings.Wide_Wide_Hash;
with Ada.Strings.Wide_Wide_Unbounded.Wide_Wide_Hash;
with Ada.Text_IO;           use Ada.Text_IO;
with Ada.Unchecked_Deallocation;

--  This package is a convenience package providing an alias for
--  :ada:ref:`Wide_Wide_String` and related types. Those aliases are mainly for
--  readability and writing shorter code. Alongside, a bunch of utility
--  functions are provided, such as conversion functions.
--
--  All our strings are encoded in UTF-32 (native endianness). This type, which
--  is not a subtype of ``String``, makes it obvious when conversions are
--  needed.

package Liblktlang_Support.Text is

   subtype Character_Type is Wide_Wide_Character;
   --  Alias for :ada:ref:`Wide_Wide_Character`. Main character type in Langkit
   --  and generated libraries.

   subtype Text_Type is Wide_Wide_String;
   --  Alias for :ada:ref:`Wide_Wide_String`. Main string type in Langkit and
   --  generated libraries.

   subtype Unbounded_Text_Type is
      Ada.Strings.Wide_Wide_Unbounded.Unbounded_Wide_Wide_String;
   --  Alias for
   --  :ada:ref:`Ada.Strings.Wide_Wide_Unbounded.Unbounded_Wide_Wide_String`.
   --  Main unbounded string type in Langkit and generated libraries.

   function Hash (Self : Unbounded_Text_Type) return Ada.Containers.Hash_Type
   renames Ada.Strings.Wide_Wide_Unbounded.Wide_Wide_Hash;
   --  Shortcut for the unbounded text type hash function

   function Hash (Self : Text_Type) return Ada.Containers.Hash_Type
   renames Ada.Strings.Wide_Wide_Hash;
   --  Shortcut for the text type hash function

   function "=" (L, R : Unbounded_Text_Type) return Boolean
   renames Ada.Strings.Wide_Wide_Unbounded."=";
   --  Shortcut for the unbounded text type equality operator

   function Text_Charset return String;
   --  Return the name of the charset used to encode :ada:ref:`Text_Type`
   --  values.

   type Transcoding_Error_Mode is (Strict, Backslash_Replace);
   --  Determine how to handle transcoding errors (in conversions between
   --  String and Text_Type).
   --
   --  * ``Strict``: propagate a ``Constraint_Error`` exception.
   --  * ``Backslash_Replace``: replace with backslash escaped sequences.

   function To_Text
     (S : String; Mode : Transcoding_Error_Mode := Strict) return Text_Type;
   --  Convenience converter for pure ASCII strings. Non-ASCII bytes are
   --  processed according to ``Mode``.

   function To_Text (UT : Unbounded_Text_Type) return Text_Type
      renames Ada.Strings.Wide_Wide_Unbounded.To_Wide_Wide_String;

   function To_Unbounded_Text (T : Text_Type) return Unbounded_Text_Type
      renames Ada.Strings.Wide_Wide_Unbounded.To_Unbounded_Wide_Wide_String;

   function Image
     (T : Text_Type; With_Quotes : Boolean := False)
      return String;
   --  Return a Python-style escaped string for ``T``. If ``With_Quote`` is
   --  True, the return string will include boundary quotes.

   procedure Process_As_String
     (Text : Text_Type;
      Proc : access procedure (S : String));
   --  Call ``Proc``, passing to it ``Text`` as a ``String``. This is useful to
   --  call APIs that work on mere strings to do conversions, such as
   --  ``GNATCOLL.Iconv``.

   function Encode (Text : Text_Type; Charset : String) return String;
   --  Use ``GNATCOLL.Iconv`` to convert ``Text`` into a ``String``
   --  encoded using the given ``Charset``. Note that this is only a
   --  convenience wrapper around ``GNATCOLL.Iconv``: for instance, if
   --  performance needs dictate to avoid secondary stack usage, please use
   --  directly ``GNATCOLL.Iconv``.

   function Decode (S : String; Charset : String) return Text_Type;
   --  Like :ada:ref:`Liblktlang_Support.Text.Encode`, but converts a string to
   --  text.

   function To_UTF8
     (Text : Text_Type) return Ada.Strings.UTF_Encoding.UTF_8_String;
   --  Encode the given text into an UTF-8 string

   function From_UTF8
     (S : Ada.Strings.UTF_Encoding.UTF_8_String) return Text_Type;
   --  Decode the given UTF-8 string into text

   procedure Write_Encoded
     (Output                   : File_Type;
      Content                  : Unbounded_String;
      From_Charset, To_Charset : String);
   --  Transcode ``Content`` (encoded in ``From_Charset``) to ``To_Charset``
   --  and write the result to ``Output``.
   --
   --  This propagates:
   --
   --  * A :ada:ref:`GNATCOLL.Iconv.Unsupported_Conversion` exception if one of
   --    the specified charset is unsupported.
   --  * A :ada:ref:`GNATCOLL.Iconv.Invalid_Sequence_Error` exception if
   --    ``Content`` contains byte sequences that are invalid according to
   --    ``From_Charset``.
   --  * A :ada:ref:`GNATCOLL.Iconv.Incomplete_Multibyte_Sequence` exception if
   --    ``Contents`` ends with an incomplete bytes sequence.

   function To_Lower (C : Character_Type) return Character_Type with Inline;
   --  Wrapper around :ada:ref:`Ada.Wide_Wide_Characters.Handling.To_Lower` to
   --  be fast on the ASCII subset.
   --
   --  Because of the table lookups involved, case folding Unicode codepoints
   --  is expensive, whereas it's very fast for the ASCII subset.
   --  Since we expect most sources to contain mostly codepoints in the ASCII
   --  subset, this function will be a faster alternative to
   --  :ada:ref:`Ada.Wide_Wide_Characters.Handling.To_Lower`.

   function To_Lower (Text : Text_Type) return Text_Type with Inline;
   --  Run ``To_Lower`` on each character of a copy of ``Text`` and return the
   --  result.

   function To_Upper (C : Character_Type) return Character_Type with Inline;
   --  Like ``To_Lower`` above, but to convert to uppercase

   function To_Upper (Text : Text_Type) return Text_Type with Inline;
   --  Run ``To_Upper`` on each character of a copy of ``Text`` and return the
   --  result.

   type Text_Access is access all Text_Type;
   type Text_Cst_Access is access constant Text_Type;

   procedure Free is new Ada.Unchecked_Deallocation (Text_Type, Text_Access);

   package Chars is
      NUL : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.NUL));
      LF : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.LF));
      CR : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.CR));
      HT : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.HT));
      FF : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.FF));
      ESC : constant Character_Type :=
         Wide_Wide_Character'Val (Character'Pos (ASCII.ESC));
   end Chars;

   ---------------------
   -- Text_Buffer_Ifc --
   ---------------------

   type Text_Buffer_Ifc is abstract tagged null record;
   --  Text buffer base class type. This defines a type that encapsulates a
   --  text buffer, and can return a specific line of it.
   --
   --  Analysis unit types implemented by libraries implement this interface,
   --  which in turns allows users to use features of
   --  :ada:ref:`Liblktlang_Support`, like pretty printing of diagnostics
   --  implemented in :ada:ref:`Liblktlang_Support.Diagnostics.Output`.
   --
   --  .. note: T821-010 - This should be an *interface*, but instead is an
   --     abstract class, because of a bug in the generated equality operator.

   function Get_Line
     (Self : Text_Buffer_Ifc; Line_Number : Positive) return Text_Type
      is abstract;
   --  Return line at index ``Line_Number``

end Liblktlang_Support.Text;
