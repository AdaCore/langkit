with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;

with Langkit_Support.Text; use Langkit_Support.Text;
with Libfoolang.Common;    use Libfoolang.Common;

package body Unit_Provider is

   type My_Unit_Provider is new Unit_Provider_Interface with null record;

   overriding function Get_Unit_Filename
     (Provider : My_Unit_Provider;
      Name     : Text_Type;
      Kind     : Analysis_Unit_Kind) return String
   is (raise Program_Error);

   overriding procedure Get_Unit_Location
     (Provider       : My_Unit_Provider;
      Name           : Text_Type;
      Kind           : Analysis_Unit_Kind;
      Filename       : in out Unbounded_String;
      PLE_Root_Index : in out Natural);

   overriding function Get_Unit
     (Provider       : My_Unit_Provider;
      Context        : Analysis_Context'Class;
      Name           : Text_Type;
      Kind           : Analysis_Unit_Kind;
      Charset        : String := "";
      Reparse        : Boolean := False) return Analysis_Unit'Class
   is (raise Program_Error);

   overriding procedure Get_Unit_And_PLE_Root
     (Provider       : My_Unit_Provider;
      Context        : Analysis_Context'Class;
      Name           : Text_Type;
      Kind           : Analysis_Unit_Kind;
      Charset        : String := "";
      Reparse        : Boolean := False;
      Unit           : in out Analysis_Unit'Class;
      PLE_Root_Index : in out Natural);

   overriding procedure Release (Provider : in out My_Unit_Provider) is null;

   -----------------------
   -- Get_Unit_Location --
   -----------------------

   overriding procedure Get_Unit_Location
     (Provider       : My_Unit_Provider;
      Name           : Text_Type;
      Kind           : Analysis_Unit_Kind;
      Filename       : in out Unbounded_String;
      PLE_Root_Index : in out Natural)
   is
      pragma Unreferenced (Provider, Kind);

      function "+" (S : String) return Unbounded_String
      renames To_Unbounded_String;
   begin
      if Name = "s1" then
         Filename := +"helper1.txt";
         PLE_Root_Index := 2;
      elsif Name = "s2" then
         Filename := +"helper2.txt";
         PLE_Root_Index := 1;
      else
         Filename := Null_Unbounded_String;
         PLE_Root_Index := 1;
      end if;
   end Get_Unit_Location;

   ---------------------------
   -- Get_Unit_And_PLE_Root --
   ---------------------------

   overriding procedure Get_Unit_And_PLE_Root
     (Provider       : My_Unit_Provider;
      Context        : Analysis_Context'Class;
      Name           : Text_Type;
      Kind           : Analysis_Unit_Kind;
      Charset        : String := "";
      Reparse        : Boolean := False;
      Unit           : in out Analysis_Unit'Class;
      PLE_Root_Index : in out Natural)
   is
      Filename : Unbounded_String;
   begin
      Provider.Get_Unit_Location (Name, Kind, Filename, PLE_Root_Index);
      if Filename = "" then
         raise Program_Error;
      end if;

      Unit :=
        Analysis_Unit'Class
          (Context.Get_From_File
             (Filename => To_String (Filename),
              Charset  => Charset,
              Reparse  => Reparse));
   end Get_Unit_And_PLE_Root;

   --------------------------
   -- Create_Unit_Provider --
   --------------------------

   function Create_Unit_Provider return Unit_Provider_Reference is
      Dummy : constant My_Unit_Provider := (null record);
   begin
      return Create_Unit_Provider_Reference (Dummy);
   end Create_Unit_Provider;

end Unit_Provider;
