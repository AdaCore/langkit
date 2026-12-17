with Ada.Text_IO; use Ada.Text_IO;

with GNATCOLL.Traces;
with Langkit_Support.Text; use Langkit_Support.Text;
with Libfoolang.Analysis;  use Libfoolang.Analysis;
with Libfoolang.Common;    use Libfoolang.Common;

with Unit_Provider; use Unit_Provider;

procedure Main is

   Empty_Buffer : aliased constant String := "";

   Main_Buffer : constant String :=
     "sm { +{s1 s2} s1 s2 a b c d e }" & ASCII.LF;

   Helper_1_Buffer : aliased constant String :=
     ""
     & "s1 { def{b c} }" & ASCII.LF
     & "s1 { def{a c} }" & ASCII.LF
     & "s1 { def{e f} }" & ASCII.LF
     & "s2 { def{e} }" & ASCII.LF;
   Helper_1_Alt_Buffer : aliased constant String := "s1 { def{b} }";

   Helper_2_Buffer     : aliased constant String := "s2 { def{e} }" & ASCII.LF;
   Helper_2_Alt_Buffer : aliased constant String :=
     ""
     & "s2 { def{e} }" & ASCII.LF
     & "s2 { def{c} }" & ASCII.LF
     & "s1 { def{d} }" & ASCII.LF;

   Ctx      : constant Analysis_Context :=
     Create_Context (Unit_Provider => Create_Unit_Provider);
   Helper_1 : constant Analysis_Unit :=
     Ctx.Get_From_Buffer ("helper1.txt", Buffer => "");
   Helper_2 : constant Analysis_Unit :=
     Ctx.Get_From_Buffer ("helper2.txt", Buffer => "");
   Main     : constant Analysis_Unit :=
     Ctx.Get_From_Buffer ("main.txt", Buffer => Main_Buffer);

   type Buffer_Style is (Empty, Regular, Alt);

   type String_Access is access constant String;
   Buffer_For : constant array (Buffer_Style, 1 .. 2) of String_Access :=
     (Empty   => (Empty_Buffer'Access, Empty_Buffer'Access),
      Regular => (Helper_1_Buffer'Access, Helper_2_Buffer'Access),
      Alt     => (Helper_1_Alt_Buffer'Access, Helper_2_Alt_Buffer'Access));

   Units : constant array (1 .. 2) of Analysis_Unit := (Helper_1, Helper_2);

   procedure Process
     (Label : String; Style : Buffer_Style; PLE_All : Boolean);
   --  Reparse helper units with empty/regular/alternative buffers (depending
   --  on ``Buffer_Style``), and if PLE_All, run PLE on the first 4 roots in
   --  ``helper1.txt``.  file contents (if not ``Empty_Buffers``). Then try to
   --  resolve all references in the main unit.

   function Visit (Node : Foo_Node'Class) return Visit_Status;
   --  If ``Node`` is a reference, try to resolve it. Return ``Into``.

   -------------
   -- Process --
   -------------

   procedure Process
     (Label : String; Style : Buffer_Style; PLE_All : Boolean) is
   begin
      Put_Line ("== " & Label & " ==");
      New_Line;

      --  Do the requested reparsing

      for I in Units'Range loop
         Units (I).Reparse (Buffer => Buffer_For (Style, I).all);
         if Units (I).Has_Diagnostics then
            for D of Units (I).Diagnostics loop
               Put_Line (Units (I).Format_GNU_Diagnostic (D));
            end loop;
            raise Program_Error;
         end if;
      end loop;

      --  If requested, run PLE on all roots in helper1.txt

      if PLE_All then
         for I in 1 .. 4 loop
            Helper_1.Populate_Lexical_Env (I);
         end loop;
      end if;

      --  Resolve all references in main.txt

      Main.Root.Traverse (Visit'Access);

      New_Line;
   end Process;

   -----------
   -- Visit --
   -----------

   function Visit (Node : Foo_Node'Class) return Visit_Status is
   begin
      if Node.Kind = Foo_Ref then
         declare
            R    : constant Ref := Node.As_Ref;
            Decl : constant Foo_Node := R.P_Resolve;
         begin
            Put_Line ("  " & Image (R.Text) & " -> " & Decl.Image);
         end;
      end if;
      return Into;
   end Visit;

begin
   GNATCOLL.Traces.Parse_Config_File;

   --  Note that the fact that we work on the same context/unit helps checking
   --  that "update after reparse" processings work as expected.

   --  No definitions: all refs should resolve to None without error

   Process ("empty", Empty, PLE_All => False);

   --  PLE not forced: only units resolved through the unit provider make their
   --  definitions reachable.

   Process ("regular", Regular, PLE_All => False);

   --  PLE still not forced, but source buffers are changed so that
   --  helper1.txt's parse tree (previously a list of multiple PLE roots) is
   --  now a single PLE root (which will not be populated), and conversely for
   --  helper2.txt.

   Process ("alt", Alt, PLE_All => False);

   --  Forced PLE on all roots in helper1.txt: refs will resolve to whatever
   --  comes first. This checks that we indeed have something different from
   --  when only one PLE root has envs populated.

   Process ("full", Regular, PLE_All => True);
end Main;
