A rule that declares its package dependencies finds the plugins installed by
these packages, without building the install directory first.

  $ write_sites_plugin_app_dune 3.15

  $ write_sites_plugin_app_sources

  $ mkdir plugin
  $ cat > plugin/dune-project <<EOF
  > (lang dune 3.15)
  > (using dune_site 0.1)
  > (package
  >  (name plugin1))
  > EOF

  $ write_sites_plugin_dune

  $ write_sites_plugin_impl

  $ mkdir test
  $ cat > test/dune <<EOF
  > (rule
  >  (alias run-app)
  >  (deps (package app) (package plugin1))
  >  (action (run %{bin:app})))
  > EOF

  $ dune build @test/run-app
  Registration of Plugin1
  Main app starts...
  Plugin1 is doing something...

Source trees installed in a site of another package are also found.

  $ cat > dune-project <<EOF
  > (lang dune 3.15)
  > (using dune_site 0.1)
  > (name app)
  > (package
  >  (name app)
  >  (sites (lib plugins) (share data)))
  > EOF

  $ cat > dune <<EOF
  > (executable
  >  (public_name app)
  >  (modes byte)
  >  (modules sites app)
  >  (libraries app.register dune-site dune-site.plugins))
  > (library
  >  (public_name app.register)
  >  (modes byte)
  >  (name registration)
  >  (modules registration))
  > (generate_sites_module
  >  (module sites)
  >  (sites app)
  >  (plugins (app plugins)))
  > EOF

  $ cat >> app.ml <<EOF
  > let () =
  >   List.iter
  >     (fun dir ->
  >        let file = Filename.concat dir "plugin1/hello.txt" in
  >        if Sys.file_exists file then print_endline (In_channel.with_open_text file In_channel.input_all))
  >     Sites.Sites.data
  > EOF

  $ mkdir -p plugin/data
  $ echo "Hello from the data of plugin1" > plugin/data/hello.txt
  $ cat >> plugin/dune <<EOF
  > (install
  >  (section (site (app data)))
  >  (source_trees (data as plugin1)))
  > EOF

  $ dune build @test/run-app
  Registration of Plugin1
  Main app starts...
  Plugin1 is doing something...
  Hello from the data of plugin1
  
