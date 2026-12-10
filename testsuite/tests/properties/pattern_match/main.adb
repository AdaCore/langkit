with Ada.Strings.Fixed;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO;           use Ada.Text_IO;

with Langkit_Support.Text;
with Libfoolang.Analysis;  use Libfoolang.Analysis;
with Libfoolang.Common;    use Libfoolang.Common;

procedure Main is
   Ctx : constant Analysis_Context := Create_Context;
   U   : constant Analysis_Unit :=
     Ctx.Get_From_Buffer
       (Filename => "main.txt",
        Buffer =>
          ""
          & ASCII.LF & "def a"
          & ASCII.LF & "    (1 + (2 + c))"
          & ASCII.LF & "def b"
          & ASCII.LF & "    ((10 + (20 + a)) + 30)"
          & ASCII.LF & "def c"
          & ASCII.LF & "    100");

   N : constant Foo_Node := U.Root;

   Def_A_Node : Def;
   Def_B_Node : Def;
   Def_C_Node : Def;
   Expr_Node  : Expr;
   Other_Node : Foo_Node;

   A_Empty   : constant Integer_Array := (1 .. 0 => <>);
   A_0       : constant Integer_Array := (1 => 0);
   A_0_1     : constant Integer_Array := (0, 1);
   A_0_1_2   : constant Integer_Array := (0, 1, 2);
   A_0_1_2_3 : constant Integer_Array := (0, 1, 2, 3);
   A_1       : constant Integer_Array := (1 => 1);
   A_1_2     : constant Integer_Array := (1, 2);
   A_1_2_3   : constant Integer_Array := (1, 2, 3);
   A_2       : constant Integer_Array := (1 => 2);

   A_Foo_Bar : constant Text_Type_Array :=
     (Langkit_Support.Text.To_Unbounded_Text ("foo"),
      Langkit_Support.Text.To_Unbounded_Text ("bar"));

   function Image (Self : Integer) return String
   is (Ada.Strings.Fixed.Trim (Self'Image, Ada.Strings.Both));

   function Image (Self : Langkit_Support.Text.Text_Type) return String
   is (Langkit_Support.Text.Image (Self, With_Quotes => True));

   function Image
     (Self : Langkit_Support.Text.Unbounded_Text_Type) return String
   is (Image (Langkit_Support.Text.To_Text (Self)));

   function Image (Self : My_Struct) return String
   is ("<MyStruct x=" & Image (X (Self)) & " y=" & Image (Y (Self)) & ">");

   function Image (Self : My_Struct2) return String
   is ("<MyStruct x=" & Image (X (Self)) & " y=" & Image (Y (Self)) & ">");

   generic
      type T is private;
      type Array_T is array (Positive range <>) of T;
      with function Image (Self : T) return String is <>;
   function Array_Image (Self : Array_T) return String;

   -----------------
   -- Array_Image --
   -----------------

   function Array_Image (Self : Array_T) return String is
      Result : Unbounded_String;
   begin
      Append (Result, "[");
      for I in Self'Range loop
         if I > Self'First then
            Append (Result, ", ");
         end if;
         Append (Result, Image (Self (I)));
      end loop;
      Append (Result, "]");
      return To_String (Result);
   end Array_Image;

   function Image is new Array_Image (Integer, Integer_Array);
   function Image is new Array_Image
     (Langkit_Support.Text.Unbounded_Text_Type, Text_Type_Array);

begin
   Put_Line ("main.adb: Running...");
   if U.Has_Diagnostics then
      for D of U.Diagnostics loop
         Put_Line (U.Format_GNU_Diagnostic (D));
      end loop;
      raise Program_Error;
   end if;

   Def_A_Node := U.Root.Child (1).As_Def;
   Def_B_Node := U.Root.Child (2).As_Def;
   Def_C_Node := U.Root.Child (3).As_Def;
   Expr_Node := Def_A_Node.F_Expr;
   Other_Node := U.Root;

   Put_Line ("p_match_binding_1(False) =");
   Put_Line ("   " & Image (N.P_Match_Binding_1 (False)));
   Put_Line ("p_match_binding_1(True) =");
   Put_Line ("   " & Image (N.P_Match_Binding_1 (True)));
   Put_Line ("p_match_binding_2(False) =");
   Put_Line ("   " & Image (N.P_Match_Binding_2 (False)));
   Put_Line ("p_match_binding_2(True) =");
   Put_Line ("   " & Image (N.P_Match_Binding_2 (True)));

   Put_Line ("p_match_bool(False) =");
   Put_Line ("   " & Image (N.P_Match_Bool (False)));
   Put_Line ("p_match_bool(True) =");
   Put_Line ("   " & Image (N.P_Match_Bool (True)));

   Put_Line ("p_match_int(5) =");
   Put_Line ("   " & Image (N.P_Match_Int (5)));
   Put_Line ("p_match_int(10) =");
   Put_Line ("   " & Image (N.P_Match_Int (10)));
   Put_Line ("p_match_int(20) =");
   Put_Line ("   " & Image (N.P_Match_Int (20)));

   Put_Line ("p_match_enum(MyEnum.A) =");
   Put_Line ("   " & Image (N.P_Match_Enum (A)));
   Put_Line ("p_match_enum(MyEnum.B) =");
   Put_Line ("   " & Image (N.P_Match_Enum (B)));
   Put_Line ("p_match_enum(MyEnum.C) =");
   Put_Line ("   " & Image (N.P_Match_Enum (C)));

   Put_Line ("p_match_string(""foo"") =");
   Put_Line ("   " & Image (N.P_Match_String ("foo")));
   Put_Line ("p_match_string(""bar"") =");
   Put_Line ("   " & Image (N.P_Match_String ("bar")));
   Put_Line ("p_match_string("""") =");
   Put_Line ("   " & Image (N.P_Match_String ("")));
   Put_Line ("p_match_string(""unknown"") =");
   Put_Line ("   " & Image (N.P_Match_String ("unknown")));

   Put_Line ("p_match_null(None) =");
   Put_Line ("   " & Image (N.P_Match_Null (No_Foo_Node)));
   Put_Line ("p_match_null(" & Other_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Null (Other_Node)));

   Put_Line ("p_match_not(0) =");
   Put_Line ("   " & Image (N.P_Match_Not (0)));
   Put_Line ("p_match_not(1) =");
   Put_Line ("   " & Image (N.P_Match_Not (1)));

   Put_Line ("p_match_or(0) =");
   Put_Line ("   " & Image (N.P_Match_Or (0)));
   Put_Line ("p_match_or(1) =");
   Put_Line ("   " & Image (N.P_Match_Or (1)));
   Put_Line ("p_match_or(20) =");
   Put_Line ("   " & Image (N.P_Match_Or (20)));
   Put_Line ("p_match_or(5) =");
   Put_Line ("   " & Image (N.P_Match_Or (5)));

   Put_Line ("p_match_type_node(None) =");
   Put_Line ("   " & Image (N.P_Match_Type_Node (No_Foo_Node)));
   Put_Line ("p_match_type_node(" & Def_A_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Node (Def_A_Node)));
   Put_Line ("p_match_type_node(" & Expr_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Node (Expr_Node)));
   Put_Line ("p_match_type_node(" & Other_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Node (Other_Node)));

   Put_Line ("p_match_type_entity(None) =");
   Put_Line ("   " & Image (N.P_Match_Type_Entity (No_Foo_Node)));
   Put_Line ("p_match_type_entity(" & Def_A_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Entity (Def_A_Node)));
   Put_Line ("p_match_type_entity(" & Expr_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Entity (Expr_Node)));
   Put_Line ("p_match_type_entity(" & Other_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Entity (Other_Node)));

   Put_Line ("p_match_type_refined_node(" & Def_A_Node.Image & ") =");
   Put_Line
     ("   " & Image (N.P_Match_Type_Refined_Node (Def_A_Node)));
   Put_Line ("p_match_type_refined_node(" & Other_Node.Image & ") =");
   Put_Line
     ("   " & Image (N.P_Match_Type_Refined_Node (Other_Node)));

   Put_Line ("p_match_type_refined_entity(" & Def_A_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Refined_Entity (Def_A_Node)));
   Put_Line ("p_match_type_refined_entity(" & Other_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Type_Refined_Entity (Other_Node)));

   Put_Line ("p_match_details_node(" & Def_A_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Details_Node (Def_A_Node)));
   Put_Line ("p_match_details_node(" & Def_B_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Details_Node (Def_B_Node)));
   Put_Line ("p_match_details_node(" & Def_C_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Details_Node (Def_C_Node)));

   Put_Line ("p_match_details_entity(" & Def_A_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Details_Entity (Def_A_Node)));
   Put_Line ("p_match_details_entity(" & Other_Node.Image & ") =");
   Put_Line ("   " & Image (N.P_Match_Details_Entity (Other_Node)));

   Put_Line ("p_match_details_call(" & Def_A_Node.Image & ", 1, 0) =");
   Put_Line ("   " & Image (N.P_Match_Details_Call (Def_A_Node, 1, 0)));
   Put_Line ("p_match_details_call(" & Def_A_Node.Image & ", 1, 2) =");
   Put_Line ("   " & Image (N.P_Match_Details_Call (Def_A_Node, 1, 2)));
   Put_Line ("p_match_details_call(" & Other_Node.Image & ", 1, 2) =");
   Put_Line ("   " & Image (N.P_Match_Details_Call (Other_Node, 1, 2)));

   Put_Line ("p_match_details_multi(" & Def_A_Node.Image & ", 1, 0) =");
   Put_Line ("   " & Image (N.P_Match_Details_Multi (Def_A_Node, 1, 0)));
   Put_Line ("p_match_details_multi(" & Def_A_Node.Image & ", 0, 2) =");
   Put_Line ("   " & Image (N.P_Match_Details_Multi (Def_A_Node, 0, 2)));
   Put_Line ("p_match_details_multi(" & Def_A_Node.Image & ", 1, 2) =");
   Put_Line ("   " & Image (N.P_Match_Details_Multi (Def_A_Node, 1, 2)));

   declare
      S1 : constant My_Struct := Create_My_Struct (1, 2);
      S2 : constant My_Struct := Create_My_Struct (3, 100);
      S3 : constant My_Struct := Create_My_Struct (200, 4);
      S4 : constant My_Struct := Create_My_Struct (200, 100);
      S5 : constant My_Struct := Create_My_Struct (5, 60);
   begin
      Put_Line ("p_match_details_destruct(" & Image (S1) & ") =");
      Put_Line ("   " & Image (N.P_Match_Details_Destruct (S1)));
      Put_Line ("p_match_details_destruct(" & Image (S2) & ") =");
      Put_Line ("   " & Image (N.P_Match_Details_Destruct (S2)));
      Put_Line ("p_match_details_destruct(" & Image (S3) & ") =");
      Put_Line ("   " & Image (N.P_Match_Details_Destruct (S3)));
      Put_Line ("p_match_details_destruct(" & Image (S4) & ") =");
      Put_Line ("   " & Image (N.P_Match_Details_Destruct (S4)));
      Put_Line ("p_match_details_destruct(" & Image (S5) & ") =");
      Put_Line ("   " & Image (N.P_Match_Details_Destruct (S5)));
   end;

   Put_Line ("p_match_any_type(" & Def_A_Node.Image & ", 1) =");
   Put_Line ("   " & Image (N.P_Match_Any_Type (Def_A_Node, 1)));
   Put_Line ("p_match_any_type(" & Def_A_Node.Image & ", 0) =");
   Put_Line ("   " & Image (N.P_Match_Any_Type (Def_A_Node, 0)));
   Put_Line ("p_match_any_type(" & Other_Node.Image & ", 0) =");
   Put_Line ("   " & Image (N.P_Match_Any_Type (Other_Node, 0)));

   Put_Line ("p_match_list_empty(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Empty (A_Empty)));
   Put_Line ("p_match_list_empty(" & Image (A_0) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Empty (A_0)));

   Put_Line ("p_match_list_empty_ellipsis(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Empty_Ellipsis (A_Empty)));
   Put_Line ("p_match_list_empty_ellipsis(" & Image (A_0) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Empty_Ellipsis (A_0)));

   Put_Line ("p_match_list_one(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One (A_Empty)));
   Put_Line ("p_match_list_one(" & Image (A_1) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One (A_1)));
   Put_Line ("p_match_list_one(" & Image (A_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One (A_2)));
   Put_Line ("p_match_list_one(" & Image (A_1_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One (A_1_2)));

   Put_Line ("p_match_list_one_ellipsis(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One_Ellipsis (A_Empty)));
   Put_Line ("p_match_list_one_ellipsis(" & Image (A_1) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One_Ellipsis (A_1)));
   Put_Line ("p_match_list_one_ellipsis(" & Image (A_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One_Ellipsis (A_2)));
   Put_Line ("p_match_list_one_ellipsis(" & Image (A_1_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_One_Ellipsis (A_1_2)));

   Put_Line ("p_match_list_many(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_Empty)));
   Put_Line ("p_match_list_many(" & Image (A_0) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_0)));
   Put_Line ("p_match_list_many(" & Image (A_0_1) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_0_1)));
   Put_Line ("p_match_list_many(" & Image (A_0_1_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_0_1_2)));
   Put_Line ("p_match_list_many(" & Image (A_1_2_3) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_1_2_3)));
   Put_Line ("p_match_list_many(" & Image (A_0_1_2_3) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many (A_0_1_2_3)));

   Put_Line ("p_match_list_many_ellipsis(" & Image (A_Empty) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_Empty)));
   Put_Line ("p_match_list_many_ellipsis(" & Image (A_0) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_0)));
   Put_Line ("p_match_list_many_ellipsis(" & Image (A_0_1) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_0_1)));
   Put_Line ("p_match_list_many_ellipsis(" & Image (A_0_1_2) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_0_1_2)));
   Put_Line ("p_match_list_many_ellipsis(" & Image (A_1_2_3) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_1_2_3)));
   Put_Line ("p_match_list_many_ellipsis(" & Image (A_0_1_2_3) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Many_Ellipsis (A_0_1_2_3)));

   Put_Line ("p_match_list_refcount(" & Image (A_Foo_Bar) & ") =");
   Put_Line ("   " & Image (N.P_Match_List_Refcount (A_Foo_Bar)));

   Put_Line ("main.adb: Done.");
end Main;
