with Tests.Connect;
with Trendy_Test.Reports;

procedure Tests.Run is
   List : constant Trendy_Test.Test_Group :=
     (1 => Tests.Connect.First'Access);
begin
   Trendy_Test.Register (List);
   Trendy_Test.Reports.Print_Basic_Report (Trendy_Test.Run);
end Tests.Run;
