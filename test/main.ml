let () = Alcotest.run "Tests" (Basic.tests @ [ ("Editor", Test_editor.tests) ])
