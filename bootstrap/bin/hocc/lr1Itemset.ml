open Basis
open! Basis.Rudiments

module T = struct
  type t = {
    items: (Lr0Item.t, Lr1Item.t, Lr0Item.cmper_witness) Ordmap.t;
    core: Lr0Itemset.t lazy_t;
  }

  let hash_fold {items; _} state =
    state |> Ordmap.hash_fold Lr1Item.hash_fold items

  let cmp {items=i0; _} {items=i1; _} =
    Ordmap.cmp Lr1Item.cmp i0 i1

  let pp {items; core} formatter =
    formatter
    |> Fmt.fmt "{items=" |> Ordmap.pp Lr1Item.pp items
    |> Fmt.fmt "; core=" |> Lr0Itemset.pp (Lazy.force core)
    |> Fmt.fmt "}"

  let fmt_hr precs symbols ?(alt=false) ?(width=0L) {items; _} formatter =
    List.fmt ~alt ~width (fun (_lr0item, lr1item) formatter ->
      formatter
      |> Lr1Item.pp_hr precs symbols lr1item
    ) (Ordmap.to_alist items) formatter
end
include T
include Identifiable.Make(T)

module Seq = struct
  type container = t
  type elm = Lr1Item.t
  type t = (Lr0Item.t, Lr1Item.t, Lr0Item.cmper_witness) Ordmap.Seq.t

  let length = Ordmap.Seq.length
  let next t =
    match Ordmap.Seq.next t with (_, lr1item), t' -> lr1item, t'

  let next_opt t =
    match Ordmap.Seq.next_opt t with
    | None -> None
    | Some ((_, lr1item), t') -> Some (lr1item, t')

  let init {items; _} =
    Ordmap.Seq.init items
end

let core_impl items =
  Ordmap.fold ~init:Lr0Itemset.empty ~f:(fun core (lr0item, _lr1item) ->
    Lr0Itemset.insert lr0item core
  ) items

let empty =
  let items = Ordmap.empty (module Lr0Item) in
  {
    items;
    core=lazy (core_impl items);
  }

let singleton (Lr1Item.{lr0item; _} as lr1item) =
  let items = Ordmap.singleton (module Lr0Item) ~k:lr0item ~v:lr1item in
  {
    items;
    core=lazy (core_impl items);
  }

let length {items; _} =
  Ordmap.length items

let is_empty {items; _} =
  Ordmap.is_empty items

let choose {items; _} =
  match Ordmap.choose items with
  | None -> None
  | Some (_, lr1item) -> Some lr1item

let get Lr1Item.{lr0item; follow} {items; _} =
  match Ordmap.mem lr0item items with
  | false -> None
  | true -> begin
      let Lr1Item.{follow=t_follow; _} = Ordmap.get_hlt lr0item items in
      match Bitset.subset t_follow follow with
      | false -> None
      | true -> Ordmap.get lr0item items
    end

let mem lr1item t =
  Option.is_some (get lr1item t)

let insert (Lr1Item.{lr0item; follow} as lr1item) ({items; _} as t) =
  match Ordmap.get lr0item items with
  | None -> begin
      let items = Ordmap.insert_hlt ~k:lr0item ~v:lr1item items in
      {items; core=lazy (core_impl items)}
    end
  | Some Lr1Item.{follow=t_follow; _} -> begin
      let lr1item' = Lr1Item.init ~lr0item ~follow:(Bitset.union follow t_follow) in
      {t with items=Ordmap.update_hlt ~k:lr0item ~v:lr1item' items}
    end

let insert_hlt (Lr1Item.{lr0item; follow} as lr1item) ({items; _} as t) =
  match Ordmap.get lr0item items with
  | None -> begin
      let items = Ordmap.insert_hlt ~k:lr0item ~v:lr1item items in
      {items; core=lazy (core_impl items)}
    end
  | Some Lr1Item.{follow=t_follow; _} -> begin
      let t_follow' = Bitset.union follow t_follow in
      match Cmp.is_eq (Bitset.cmp t_follow t_follow') with
      | true -> halt "Item already present"
      | false -> begin
          let lr1item' = Lr1Item.init ~lr0item ~follow:t_follow' in
          {t with items=Ordmap.update_hlt ~k:lr0item ~v:lr1item' items}
        end
    end

let merge1 (Lr1Item.{lr0item; follow} as lr1item) ({items; _} as t) =
  match Ordmap.get lr0item items with
  | None -> begin
      let items = Ordmap.insert_hlt ~k:lr0item ~v:lr1item items in
      true, {items; core=lazy (core_impl items)}
    end
  | Some Lr1Item.{follow=t_follow; _} -> begin
      let strict_superset = not (Bitset.is_empty (Bitset.diff follow t_follow)) in
      let lr1item' = Lr1Item.init ~lr0item ~follow:(Bitset.union follow t_follow) in
      strict_superset, {t with items=Ordmap.update_hlt ~k:lr0item ~v:lr1item' items}
    end

let remove Lr1Item.{lr0item; follow} ({items; _} as t) =
  match Ordmap.get lr0item items with
  | None -> t
  | Some Lr1Item.{follow=t_follow; _} -> begin
      let follow' = Bitset.diff t_follow follow in
      match Bitset.is_empty follow' with
      | true -> begin
          let items = Ordmap.remove lr0item items in
          {items; core=lazy (core_impl items)}
        end
      | false -> begin
          let lr1item' = Lr1Item.init ~lr0item ~follow:follow' in
          {t with items=Ordmap.update_hlt ~k:lr0item ~v:lr1item' items}
        end
    end

let fold_until ~init ~f {items; _} =
  Ordmap.fold_until ~init ~f:(fun accum (_, lr1item) -> f accum lr1item) items

let fold ~init ~f {items; _} =
  Ordmap.fold ~init ~f:(fun accum (_, lr1item) -> f accum lr1item) items

let union t0 t1 =
  fold ~init:t1 ~f:(fun t lr1item -> insert lr1item t) t0

let merge t0 t1 =
  fold ~init:(false, t1) ~f:(fun (strict_superset, t) lr1item ->
    let lr1item_strict_superset, t = merge1 lr1item t in
    strict_superset || lr1item_strict_superset, t
  ) t0

let of_items items =
  {items; core=lazy (core_impl items)}

let inter t0 t1 =
  match is_empty t0, is_empty t1 with
  | true, _
  | _, true -> empty
  | false, false -> begin
      Ordmap.inter ~vinter:(fun lr0item lr1item0 lr1item1 ->
        let follow = Bitset.inter Lr1Item.(lr1item0.follow) Lr1Item.(lr1item1.follow) in
        match Bitset.is_empty follow with
        | true -> None
        | false -> begin
            let lr1item = Lr1Item.init ~lr0item ~follow in
            Some lr1item
          end
      ) t0.items t1.items
      |> of_items
    end

let diff t0 t1 =
  match is_empty t0, is_empty t1 with
  | true, _ -> empty
  | _, true -> t0
  | false, false -> begin
      Ordmap.diff ~vdiff:(fun lr0item lr1item0 lr1item1 ->
        let follow = Bitset.diff Lr1Item.(lr1item0.follow) Lr1Item.(lr1item1.follow) in
        match Bitset.is_empty follow with
        | true -> None
        | false -> begin
            let lr1item = Lr1Item.init ~lr0item ~follow in
            Some lr1item
          end
      ) t0.items t1.items
      |> of_items
    end

let core {core; _} =
  Lazy.force core

let is_start {items; _} =
  Ordmap.fold_until ~init:false ~f:(fun _ (Lr0Item.{dot; _}, _lr1item) ->
    let is_start = Uns.(dot = 0L) in
    is_start, is_start
  ) items

let start_symbol_index {items; _} =
  Ordmap.fold_until ~init:None ~f:(fun _ (Lr0Item.{prod={lhs_index; _}; dot}, _lr1item) ->
    let is_start = Uns.(dot = 0L) in
    match is_start with
    | false -> None, false
    | true -> Some lhs_index, true
  ) items
  |> Option.value_hlt

let is_accept t =
  fold_until ~init:true ~f:(fun _ lr1item ->
    match Lr1Item.is_accept lr1item with is_accept -> is_accept, not is_accept
  ) t

let compat_lr t0 t1 =
  assert (Lr0Itemset.( = ) (core t0) (core t1));
  t0 = t1

let compat_pgm t0 t1 =
  let rec f o_seq t_seq = begin
    let rec compat_weak_follow_inner o_seq t_seq o_follow t_follow = begin
      match Seq.next_opt o_seq, Seq.next_opt t_seq with
      | None, None -> true
      | Some (Lr1Item.{follow=o_follow'; _}, o_seq'), Some (Lr1Item.{follow=t_follow'; _}, t_seq')
        -> begin
            (* Require weakly compatible follow sets for all follow set pairings, as defined by the
             * Pager(1977) algorithm, and as refined by Menhir to prevent phantom conflicts
             * accompanying actual conflicts. *)
            match
              (Bitset.subset (Bitset.union t_follow o_follow') (Bitset.inter o_follow t_follow')),
              (Bitset.subset (Bitset.union o_follow t_follow') (Bitset.inter t_follow o_follow'))
            with
            | true, true -> compat_weak_follow_inner o_seq' t_seq' o_follow t_follow
            | _ -> false
          end
      | None, Some _
      | Some _, None -> not_reached ()
    end in
    match Seq.next_opt o_seq, Seq.next_opt t_seq with
    | None, None -> true
    | Some (Lr1Item.{follow=o_follow; _}, o_seq'), Some (Lr1Item.{follow=t_follow; _}, t_seq') ->
      compat_weak_follow_inner o_seq' t_seq' o_follow t_follow && f o_seq' t_seq'
    | None, Some _
    | Some _, None -> not_reached ()
  end in
  assert (Lr0Itemset.( = ) (core t0) (core t1));
  match Uns.(=) (length t0) (length t1) with
  | false -> false
  | true -> begin
      let o_seq = Seq.init t0 in
      let t_seq = Seq.init t1 in
      f o_seq t_seq
    end

let compat_lalr t0 t1 =
  assert (Lr0Itemset.( = ) (core t0) (core t1));
  true
