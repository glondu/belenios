(**************************************************************************)
(*                                BELENIOS                                *)
(*                                                                        *)
(*  Copyright © 2026-2026 Inria                                           *)
(*                                                                        *)
(*  This program is free software: you can redistribute it and/or modify  *)
(*  it under the terms of the GNU Affero General Public License as        *)
(*  published by the Free Software Foundation, either version 3 of the    *)
(*  License, or (at your option) any later version, with the additional   *)
(*  exemption that compiling, linking, and/or using OpenSSL is allowed.   *)
(*                                                                        *)
(*  This program is distributed in the hope that it will be useful, but   *)
(*  WITHOUT ANY WARRANTY; without even the implied warranty of            *)
(*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU     *)
(*  Affero General Public License for more details.                       *)
(*                                                                        *)
(*  You should have received a copy of the GNU Affero General Public      *)
(*  License along with this program.  If not, see                         *)
(*  <http://www.gnu.org/licenses/>.                                       *)
(**************************************************************************)

open Js_of_ocaml
open Js_of_ocaml_tyxml
open Tyxml_js.Html
open Belenios
open Belenios_js.Common
open Booth_model

type t = {
  contents : Html_types.div_content_fun elt;
  get : unit -> Answer.result;
  set_alerts : int list -> unit;
  update_layout : unit -> unit;
}

let mapi_to_list f xs = Array.to_list (Array.mapi f xs)

let set_input_alerts inputs candidates =
  Array.iteri (fun i x -> Ui.set_alert x (List.mem i candidates)) inputs

(* Vote for some answers *)

let make_select ~language ~index ~on_change (q : Question.Homomorphic.question)
    =
  let open (val !Belenios_js.I18n.gettext) in
  let n = Array.length q.answers in
  let make_choice ?style i label =
    let id = Printf.sprintf "question_%d__choice_%d" index i in
    if q.min = 1 && q.max = 1 then
      Ui.choice ?style `Radio ~id
        ~name:(Printf.sprintf "question_%d_" index)
        ~value:(Printf.sprintf "choice_%d" i)
        ~label ~checked:false on_change
    else Ui.choice ?style `Checkbox ~id ~name:id ~label ~checked:false on_change
  in
  let choices = Array.mapi (fun i x -> make_choice i (Ui.markup x)) q.answers in
  let blank =
    if q.blank then
      [| make_choice ~style:"margin-top: 30px;" n (txt @@ s_ "Blank vote") |]
    else [||]
  in
  let inputs, contents = Array.split (Array.append choices blank) in
  {
    contents =
      div
        ~a:
          (a_class [ "classic-vote-candidates-list"; "noselect" ]
          :: Ui.language_attributes language)
        (Array.to_list contents);
    get =
      (fun () ->
        let blank = q.blank && Ui.is_checked inputs.(n) in
        Answer.select q ~blank
          (Array.init n (fun i -> Ui.is_checked inputs.(i))));
    set_alerts = set_input_alerts inputs;
    update_layout = ignore;
  }

(* Vote for a list, and some of its candidates *)

let make_lists ~language ~index ~on_change (q : Question.Lists.question) =
  (* the first element of each list is the list itself *)
  let checked = Array.map (Array.map (fun _ -> false)) q.answers in
  let container =
    div
      ~a:
        (a_class [ "lists-vote-candidates-list"; "noselect" ]
        :: Ui.language_attributes language)
      []
  in
  let dom = Tyxml_js.To_dom.of_div container in
  let rec make_list i names =
    let is_selected = checked.(i).(0) in
    let make_candidate j name =
      let id = Printf.sprintf "question_%d__choice_%d_candidate_%d" index i j in
      let rec this =
        lazy
          (Ui.choice `Checkbox ~id ~name:id ~label:(Ui.markup name)
             ~checked:checked.(i).(j + 1)
             (fun () ->
               checked.(i).(j + 1) <- Ui.is_checked (fst (Lazy.force this));
               on_change ()))
      in
      snd (Lazy.force this)
    in
    let select _ =
      if not checked.(i).(0) then (
        Array.iteri
          (fun k xs -> Array.fill xs 0 (Array.length xs) (k = i))
          checked;
        render ();
        on_change ());
      true
    in
    let candidates = Array.sub names 1 (Array.length names - 1) in
    div
      ~a:
        [
          a_class
            ("candidate-list" :: (if is_selected then [] else [ "clickable" ]));
          a_onclick select;
        ]
      (div
         ~a:[ a_class [ "candidate-list__list-name" ] ]
         [ Ui.markup names.(0) ]
      ::
      (if is_selected then [ div (mapi_to_list make_candidate candidates) ]
       else []))
  and render () = replace_contents dom (mapi_to_list make_list q.answers) in
  render ();
  {
    contents = container;
    get = (fun () -> Answer.lists checked);
    set_alerts = ignore;
    update_layout = ignore;
  }

(* The blank vote of majority judgment and preferential voting questions.
   [set_disabled] is called with the new value when it changes. *)

type blank = {
  is_blank : unit -> bool;
  set_blank_alert : bool -> unit;
  blank_contents : Html_types.div elt list;
}

let make_blank ~allowed ~index ~on_change set_disabled =
  let open (val !Belenios_js.I18n.gettext) in
  if allowed then
    let id = Printf.sprintf "question_%d__blank-vote" index in
    let rec this =
      lazy
        (Ui.choice `Checkbox ~id ~name:id
           ~style:"margin: 50px auto 30px; max-width: 400px;"
           ~label:(txt @@ s_ "Blank vote")
           ~checked:false
           (fun () ->
             set_disabled (is_blank ());
             on_change ()))
    and is_blank () = Ui.is_checked (fst (Lazy.force this)) in
    let input, contents = Lazy.force this in
    {
      is_blank;
      set_blank_alert = Ui.set_alert input;
      blank_contents = [ contents ];
    }
  else
    {
      is_blank = (fun () -> false);
      set_blank_alert = ignore;
      blank_contents = [];
    }

(* Majority judgment: give a grade to each candidate. There are two layouts,
   depending on the width of the window. *)

let make_majority_judgment ~language ~index ~on_change
    (q : Question.Non_homomorphic.question)
    ({ blank; grades } : Question.Non_homomorphic.mj_extra) =
  let open (val !Belenios_js.I18n.gettext) in
  let n = Array.length q.answers in
  let selected = Array.make n None in
  let alerts = ref [] in
  (* elements to highlight, and the corresponding classes *)
  let rows = ref [||] in
  let show_alerts () =
    Array.iteri (fun i (e, c) -> Ui.set_class e c (List.mem i !alerts)) !rows
  in
  let number_of_grades = Array.length grades in
  let style_of_grade variable i =
    match Ui.grade_color ~number_of_grades i with
    | None -> ""
    | Some color -> Printf.sprintf "%s: %s;" variable color
  in
  let make_big_candidate i name =
    let block = "majority-judgment-vote-big-candidate" in
    let prefix = Printf.sprintf "question_%d__candidate_%d" index i in
    let make_grade j grade =
      let id = Printf.sprintf "%s_grade_%d" prefix j in
      let onchange _ =
        selected.(i) <- Some j;
        on_change ();
        true
      in
      let a =
        [
          a_input_type `Radio;
          a_class [ block ^ "__grade__input" ];
          a_id id;
          a_name prefix;
          a_value (string_of_int j);
          a_onchange onchange;
        ]
      in
      let a = if selected.(i) = Some j then a_checked () :: a else a in
      div
        ~a:
          [
            a_class [ block ^ "__grade"; "clickable" ];
            a_style
              (style_of_grade "--majority-judgment-available-grade-color" j);
          ]
        [
          Tyxml_js.Html.input ~a ();
          label
            ~a:[ a_label_for id; a_class [ block ^ "__grade__label" ] ]
            [
              span ~a:[ a_class [ "radio-button-appearance" ] ] [];
              span
                ~a:[ a_class [ block ^ "__grade__label__label" ] ]
                [ txt grade ];
            ];
        ]
    in
    let contents =
      div
        ~a:[ a_class [ block ] ]
        [
          div
            ~a:[ a_class [ block ^ "__candidate-info" ] ]
            [
              div
                ~a:
                  (a_class [ block ^ "__candidate-info__label" ]
                  :: Ui.language_attributes language)
                [ Ui.markup name ];
            ];
          div
            ~a:[ a_class [ block ^ "__available-grades" ] ]
            (mapi_to_list make_grade grades);
        ]
    in
    ((Tyxml_js.To_dom.of_div contents, block ^ "--with-alert"), contents)
  in
  let make_small_candidate i name =
    let block = "majority-judgment-vote-small-candidate" in
    let option_ j grade = option ~a:[ a_value (string_of_int j) ] (txt grade) in
    let grade_selector =
      Tyxml_js.Html.select
        ~a:
          (a_class [ block ^ "__grade-selector"; "select-css" ]
          :: Ui.language_attributes language)
        (option ~a:[ a_value "" ] (txt @@ s_ "Please select an option")
        :: mapi_to_list option_ grades)
    in
    let contents =
      div
        ~a:[ a_class [ block ] ]
        [
          div
            ~a:
              (a_class [ block ^ "__candidate-info" ]
              :: Ui.language_attributes language)
            [ Ui.markup name ];
          grade_selector;
        ]
    in
    let dom = Tyxml_js.To_dom.of_div contents in
    let select_dom = Tyxml_js.To_dom.of_select grade_selector in
    (* the stylesheet relies on data-value *)
    let show_selected () =
      let data_value = Js.string "data-value" and style = Js.string "style" in
      match selected.(i) with
      | None ->
          select_dom##removeAttribute data_value;
          dom##removeAttribute style
      | Some j ->
          select_dom##setAttribute data_value (Js.string (string_of_int j));
          dom##setAttribute style
            (Js.string (style_of_grade "--selected-grade-color" j))
    in
    select_dom##.value :=
      Js.string
        (match selected.(i) with None -> "" | Some j -> string_of_int j);
    show_selected ();
    select_dom##.onchange :=
      Dom_html.handler (fun _ ->
          selected.(i) <- int_of_string_opt (Js.to_string select_dom##.value);
          show_selected ();
          on_change ();
          Js._true);
    ((dom, block ^ "--with-alert"), contents)
  in
  let container =
    div
      ~a:[ a_class [ "majority-judgment-vote-candidates-list"; "noselect" ] ]
      []
  in
  let container_dom = Tyxml_js.To_dom.of_div container in
  let blank =
    make_blank ~allowed:blank ~index ~on_change
      (Ui.set_class container_dom
         "majority-judgment-vote-candidates-list--blank-vote-is-selected")
  in
  let render () =
    let make f =
      let rows_, contents = Array.split (Array.mapi f q.answers) in
      rows := rows_;
      Array.to_list contents @ blank.blank_contents
    in
    replace_contents container_dom
      (if Ui.is_narrow () then
         [
           div
             ~a:[ a_class [ "majority-judgment-vote-small-candidates-list" ] ]
             (make make_small_candidate);
         ]
       else
         let total_length =
           Array.fold_left (fun a x -> a + String.length x) 0 grades
         in
         let is_wide = number_of_grades > 8 || total_length > 70 in
         let block = "majority-judgment-vote-big-candidates-list" in
         let candidates =
           div
             ~a:
               [
                 a_class
                   (block :: "noselect"
                   :: (if is_wide then [ block ^ "--wide" ] else []));
               ]
             (make make_big_candidate)
         in
         if is_wide then
           (* the list is not in the flow: reserve approximately its height *)
           let height = 100 * List.(length blank.blank_contents + n) in
           [
             candidates;
             div
               ~a:
                 [
                   a_class [ block ^ "-spacer" ];
                   a_style (Printf.sprintf "height: %dpx;" height);
                 ]
               [];
           ]
         else [ candidates ]);
    show_alerts ()
  in
  render ();
  {
    contents = container;
    get =
      (fun () -> Answer.majority_judgment ~blank:(blank.is_blank ()) selected);
    set_alerts =
      (fun candidates ->
        alerts := candidates;
        show_alerts ();
        blank.set_blank_alert (List.mem n candidates));
    update_layout = render;
  }

(* Preferential voting *)

let make_candidate_id ~index i =
  Printf.sprintf "question_%d__candidate_%d" index i

(* The menu of a candidate, to move it. Each option has a value, a label, and
   an action. *)
let make_move_menu ~disabled options =
  let open (val !Belenios_js.I18n.gettext) in
  let menu =
    let a =
      [ a_class [ "preferential-voting__candidate-select-destination" ] ]
    in
    Tyxml_js.Html.select
      ~a:(if disabled then a_disabled () :: a else a)
      (option ~a:[ a_value "default" ] (txt @@ s_ "Move to")
      :: List.map
           (fun (value, label, _) -> option ~a:[ a_value value ] (txt label))
           options)
  in
  let dom = Tyxml_js.To_dom.of_select menu in
  dom##.onchange :=
    Dom_html.handler (fun _ ->
        let value = Js.to_string dom##.value in
        List.iter (fun (x, _, f) -> if x = value then f ()) options;
        Js._true);
  menu

let make_column ~title ?(actions = []) candidates =
  div
    ~a:[ a_class [ "preferential-voting__column-container"; "noselect" ] ]
    [
      div
        ~a:[ a_class [ "preferential-voting__column-header" ] ]
        (h3 ~a:[ a_class [ "preferential-voting__column-title" ] ] [ txt title ]
        :: actions);
      div
        ~a:[ a_class [ "preferential-voting__column-candidate-list" ] ]
        candidates;
    ]

(* [make_columns] is given the current ranking, and functions to change it: it
   is called again after each change. *)
let make_preferential ~index ~on_change ~blank ~ranking ~get_ranks make_columns
    =
  let ranking = ref ranking in
  let ui = div ~a:[ a_class [ "preferential-voting-ui" ] ] [] in
  let ui_dom = Tyxml_js.To_dom.of_div ui in
  let container =
    div ~a:[ a_class [ "preferential-voting-candidates-list"; "noselect" ] ] []
  in
  let container_dom = Tyxml_js.To_dom.of_div container in
  let rec render ~disabled =
    replace_contents ui_dom (make_columns ~disabled ~move ~update !ranking)
  and update x =
    ranking := x;
    render ~disabled:false;
    on_change ()
  and move ~before i place =
    update (Ranking.move ?before i place !ranking);
    (* the menu that had the focus has been replaced *)
    let selector = Printf.sprintf "#%s select" (make_candidate_id ~index i) in
    let$ e = ui_dom##querySelector (Js.string selector) in
    (Js.Unsafe.coerce e)##focus
      object%js
        val preventScroll = Js._true
      end
  in
  let blank =
    make_blank ~allowed:blank ~index ~on_change (fun disabled ->
        Ui.set_class container_dom
          "preferential-voting-candidates-list--blank-vote-is-selected" disabled;
        render ~disabled)
  in
  render ~disabled:false;
  replace_contents container_dom
    [
      div
        ~a:[ a_class [ "preferential-voting-ui-container" ] ]
        (ui :: blank.blank_contents);
    ];
  {
    contents = container;
    get =
      (fun () ->
        Answer.preferential ~blank:(blank.is_blank ()) (get_ranks !ranking));
    set_alerts = ignore;
    update_layout = ignore;
  }

let make_candidate_label name =
  div
    ~a:[ a_class [ "preferential-voting__candidate-label" ] ]
    [ Ui.markup name ]

(* With equality: the voter can add and delete levels *)
let make_schulze ~index ~on_change (q : Question.Non_homomorphic.question)
    ({ blank } : Question.Non_homomorphic.schulze_extra) =
  let open (val !Belenios_js.I18n.gettext) in
  let make_columns ~disabled ~move ~update (ranking : Ranking.t) =
    let make_column (place : Ranking.place) candidates =
      let destinations =
        List.mapi
          (fun i _ ->
            ( Ranking.Level i,
              Printf.sprintf "column-%d" i,
              Printf.sprintf (f_ "Preference %d") (i + 1) ))
          ranking.levels
        @ [ (Not_ranked, "not-ranked", s_ "Not ranked") ]
      in
      let _, _, title = List.find (fun (x, _, _) -> x = place) destinations in
      let make_candidate i =
        let options =
          List.filter_map
            (fun (x, value, label) ->
              if x = place then None
              else Some (value, label, fun () -> move ~before:None i x))
            destinations
        in
        div
          ~a:
            [
              a_class [ "preferential-voting__candidate" ];
              a_id (make_candidate_id ~index i);
            ]
          [
            make_candidate_label q.answers.(i); make_move_menu ~disabled options;
          ]
      in
      let delete level () =
        match Ranking.delete_level level ranking with
        | Some x -> update x
        | None ->
            alert
            @@ s_
                 "You can delete a level of preference only if it is empty. \
                  Please first move the candidates it contains to other \
                  preference levels."
      in
      let actions =
        match place with
        | Not_ranked -> []
        | Level i ->
            let block = "preferential-voting__column-actions" in
            let button =
              Ui.nice_button `White "×" ~disabled
                ~title:(s_ "Delete this preference level")
                ~classes:
                  [
                    block ^ "__action";
                    block ^ "__action__delete-preference-level";
                  ]
                (delete i)
            in
            [ div ~a:[ a_class [ block ] ] [ button ] ]
      in
      let insert_button =
        let block = "preferential-voting-ui__level-creator" in
        let i =
          match place with
          | Level i -> i
          | Not_ranked -> List.length ranking.levels
        in
        div
          ~a:[ a_class [ block; "noselect" ] ]
          [
            Ui.nice_button `White ~disabled
              ~classes:[ block ^ "__add-icon" ]
              (s_ "+ Add a preference level here")
              (fun () -> update (Ranking.insert_level i ranking));
          ]
      in
      div
        [
          insert_button;
          make_column ~title ~actions (List.map make_candidate candidates);
        ]
    in
    List.mapi (fun i xs -> make_column (Level i) xs) ranking.levels
    @ [ make_column Not_ranked ranking.not_ranked ]
  in
  make_preferential ~index ~on_change ~blank make_columns
    ~ranking:(Ranking.create ~levels:2 (Array.length q.answers))
    ~get_ranks:Ranking.ranks_of_levels

(* Without equality: the ranked candidates are in a single ordered level *)
let make_stv ~index ~on_change (q : Question.Non_homomorphic.question)
    ({ blank; _ } : Question.Non_homomorphic.stv_extra) =
  let open (val !Belenios_js.I18n.gettext) in
  let make_columns ~disabled ~move ~update:_ (ranking : Ranking.t) =
    let ranked = List.concat ranking.levels in
    let n = List.length ranked in
    let to_ranked label i =
      ("ranked", label, fun () -> move ~before:None i (Ranking.Level 0))
    in
    (* [position] is the one of [i], if it is ranked *)
    let make_options position i =
      let unrank =
        match position with
        | None -> []
        | Some _ ->
            let f () = move ~before:None i Ranking.Not_ranked in
            [ ("not-ranked", s_ "Not ranked", f) ]
      in
      let above =
        List.mapi
          (fun j before ->
            if position = Some j || position = Some (j - 1) then None
            else
              Some
                ( Printf.sprintf "ranked~%d" j,
                  Printf.sprintf (f_ "Above position %d") (j + 1),
                  fun () -> move ~before:(Some before) i (Ranking.Level 0) ))
          ranked
        |> List.filter_map Fun.id
      in
      let below =
        if n = 0 then [ to_ranked (s_ "Ranked") i ]
        else if position = Some (n - 1) then []
        else [ to_ranked (Printf.sprintf (f_ "Below position %d") n) i ]
      in
      List.concat [ unrank; above; below ]
    in
    let make_candidate position i =
      let block = "preferential-voting-without-equality" in
      let rank =
        match position with
        | None -> ""
        | Some position -> Printf.sprintf "%d." (position + 1)
      in
      div
        ~a:
          [
            a_class [ block ^ "__candidate-container" ];
            a_id (make_candidate_id ~index i);
          ]
        [
          div ~a:[ a_class [ block ^ "__candidate-rank" ] ] [ txt rank ];
          div
            ~a:[ a_class [ block ^ "__candidate" ] ]
            [
              make_candidate_label q.answers.(i);
              make_move_menu ~disabled (make_options position i);
            ];
        ]
    in
    [
      make_column ~title:(s_ "Ranked")
        (List.mapi (fun j i -> make_candidate (Some j) i) ranked);
      make_column ~title:(s_ "Not ranked")
        (List.map (make_candidate None) ranking.not_ranked);
    ]
  in
  make_preferential ~index ~on_change ~blank make_columns
    ~ranking:(Ranking.create ~levels:1 (Array.length q.answers))
    ~get_ranks:Ranking.ranks_of_positions

(* Give a number to each candidate *)

let make_numbers ~language ~index ~on_change
    (q : Question.Non_homomorphic.question) =
  let make_candidate i name =
    let id = Printf.sprintf "question_%d__choice_%d" index i in
    let input, get =
      input `Number ~value:"0"
        ~a:[ a_id id; a_name id; a_input_min (`Number 0) ]
        ~onchange:(fun _ -> on_change ())
    in
    let contents =
      div
        ~a:[ a_class [ "candidate-with-input"; "clickable" ] ]
        [
          input;
          label
            ~a:[ a_label_for id ]
            [ span ~a:[ a_class [ "candidate-info" ] ] [ Ui.markup name ] ];
        ]
    in
    ((Tyxml_js.To_dom.of_div contents, get), contents)
  in
  let candidates, contents =
    Array.split (Array.mapi make_candidate q.answers)
  in
  {
    contents =
      div
        ~a:
          (a_class [ "generic-vote-candidates-list"; "noselect" ]
          :: Ui.language_attributes language)
        (Array.to_list contents);
    get =
      (fun () ->
        Answer.numbers
          (Array.map (fun (_, get) -> int_of_string_opt (get ())) candidates));
    set_alerts =
      (fun alerts ->
        Array.iteri
          (fun i (e, _) ->
            Ui.set_class e "candidate-with-input--with-alert"
              (List.mem i alerts))
          candidates);
    update_layout = ignore;
  }

let make ~language ~index ~on_change = function
  | Answer.Select q -> make_select ~language ~index ~on_change q
  | Lists q -> make_lists ~language ~index ~on_change q
  | Majority_judgment (q, x) ->
      make_majority_judgment ~language ~index ~on_change q x
  | Schulze (q, x) -> make_schulze ~index ~on_change q x
  | Stv (q, x) -> make_stv ~index ~on_change q x
  | Numbers q -> make_numbers ~language ~index ~on_change q
