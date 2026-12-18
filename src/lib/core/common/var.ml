module Variable = struct

  type t = int

  (* The copies of a variable (cf. [refresh]) share its record, so that what is
     attached to one of them is attached to all. [origin] is the variable the
     record was created for. *)
  type data = { name:string option ; mutable pos:Position.t ;
                mutable name_pos:Position.t ; mutable sig_pos:Position.t list ;
                mutable assign_pos:Position.t list ; origin:t }
  let data : (int, data) Hashtbl.t = Hashtbl.create 100

  let compare = Int.compare
  let equal = Int.equal

  let next_id =
    let last = ref 0 in
    fun () ->
      last := !last + 1 ;
      !last

  let create display_name =
    let id = next_id () in
    Hashtbl.add data id { name=display_name ; pos=Position.dummy ;
                          name_pos=Position.dummy ; sig_pos=[] ; assign_pos=[] ;
                          origin=id } ;
    id

  let refresh id =
    let v = Hashtbl.find data id in
    let id = next_id () in
    Hashtbl.add data id v ;
    id

  let representant id = (Hashtbl.find data id).origin

  let attach_location id loc = (Hashtbl.find data id).pos <- loc
  let get_location id = (Hashtbl.find data id).pos

  let attach_name_location id loc = (Hashtbl.find data id).name_pos <- loc
  let get_name_location id = (Hashtbl.find data id).name_pos

  let attach_sig_location id loc =
    let v = Hashtbl.find data id in
    v.sig_pos <- loc::v.sig_pos
  let get_sig_locations id = (Hashtbl.find data id).sig_pos

  let attach_assign_location id loc =
    let v = Hashtbl.find data id in
    v.assign_pos <- loc::v.assign_pos
  let get_assign_locations id = (Hashtbl.find data id).assign_pos

  let get_name id = (Hashtbl.find data id).name

  let show t =
    match get_name t with
    | None -> string_of_int t
    | Some str -> str

  let show_uniq id =
    let prefix = match get_name id with None -> "" | Some str -> str in
    prefix^"_"^(string_of_int id)

  let pp fmt t = Format.fprintf fmt "%s" (show t)
  let pp_uniq fmt t = Format.fprintf fmt "%s" (show_uniq t)
end

module VarMap = Map.Make(Variable)
module VarSet = Set.Make(Variable)