open Import

(** [add_packages_env context ~base dune_file packages]
    Modify [base] in [context] to include the site locations discovered from
    [packages] and [dune_file] *)
val add_packages_env
  :  Context_name.t
  -> base:Env.t
  -> Dune_file.t list
  -> Package.t Dune_lang.Package_name.Map.t
  -> Env.t Memo.t

val dune_dir_locations_env_var : Env.Var.t

(** [dir_locations ~roots ~init package_sections] adds to [init] the locations
    of the sections of the packages, installed in [roots]. *)
val dir_locations
  :  roots:Path.t Install.Roots.t
  -> init:Dune_site_private.entry list
  -> Section.Set.t Package.Name.Map.t
  -> Dune_site_private.entry list
