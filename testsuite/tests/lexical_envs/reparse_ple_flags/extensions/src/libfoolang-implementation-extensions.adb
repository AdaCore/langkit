package body Libfoolang.Implementation.Extensions is

   -------------------------------
   -- Id_P_Populate_Second_Root --
   -------------------------------

   function Id_P_Populate_Second_Root (Node : Bare_Id) return Boolean is
   begin
      Populate_Lexical_Env (Node.Unit, 2);
      return True;
   end Id_P_Populate_Second_Root;

end Libfoolang.Implementation.Extensions;
