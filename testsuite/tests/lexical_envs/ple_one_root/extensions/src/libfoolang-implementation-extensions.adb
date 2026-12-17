package body Libfoolang.Implementation.Extensions is

   ------------------------------------
   -- Id_P_Referenced_Scope_Or_Error --
   ------------------------------------

   function Id_P_Referenced_Scope_Or_Error
     (Node : Bare_Id; Or_Error : Boolean) return Bare_Scope
   is
      function Error (Message : String) return Bare_Scope
      is (if Or_Error
          then raise Property_Error with Message
          else null);

      Name           : constant Text_Type := +Get_Symbol (Node);
      Kind           : Analysis_Unit_Kind := Unit_Specification;
      Unit           : Internal_Unit;
      PLE_Root_Index : Positive;
      Root           : Bare_Foo_Node;
   begin
      Get_Unit_And_PLE_Root
        (Node.Unit.Context, Name, Kind, Unit, PLE_Root_Index);
      Populate_Lexical_Env (Unit, PLE_Root_Index);

      Root := Unit.Ast_Root;
      if Root = null then
         return Error ("empty unit");
      elsif Root.Kind = Foo_Scope and then PLE_Root_Index = 1 then
         return Root;
      elsif
         Root.Kind = Foo_Scope_List
         and then Children_Count (Root) >= PLE_Root_Index
      then
         return Child (Root, PLE_Root_Index);
      else
         return Error ("scope not found");
      end if;
   end Id_P_Referenced_Scope_Or_Error;

end Libfoolang.Implementation.Extensions;
