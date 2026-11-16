(* Scores. A matched character is worth [s_match] plus its position's
   bonus; one that directly follows the previous match gets at least
   [b_consec] instead. A gap of g characters between two matches costs
   [gap_open + (g - 1) * gap_ext]; characters before the first match cost
   one each, up to [lead_cap]. *)
let s_match = 16
let b_first = 10
let b_boundary = 8
let b_camel = 7
let b_digit = 4
let b_consec = 8
let gap_open = 3
let gap_ext = 1
let lead_cap = 8

(* Larger than anything else a non-prefix match can gain over a prefix one
   (at most [b_first] on its first character, and a gap of [gap_open]). *)
let b_prefix = 32
let neg = -(1 lsl 28)

type t = {
  mutable q : Bytes.t;
  mutable m : int;
  mutable lo : int array;  (* earliest possible position of each query char *)
  mutable hi : int array;  (* latest *)
  mutable pos : int array;
  mutable sc : int array;  (* m x n: best score with query char i at j *)
  mutable bk : int array;  (* where query char i - 1 was, for that score *)
  mutable h_s : int array;  (* top-k heap: score, length, index *)
  mutable h_l : int array;
  mutable h_i : int array;
}

let create () =
  { q = Bytes.empty; m = 0; lo = [||]; hi = [||]; pos = [||]; sc = Array.make 1024 0;
    bk = Array.make 1024 0; h_s = [||]; h_l = [||]; h_i = [||] }

let[@inline] lower c =
  let k = Char.code c in
  if k >= 65 && k <= 90 then Char.unsafe_chr (k + 32) else c

let set_query t s =
  let m = String.length s in
  t.q <- Bytes.init m (fun i -> lower (String.unsafe_get s i));
  t.m <- m;
  if Array.length t.lo < m then begin
    t.lo <- Array.make m 0;
    t.hi <- Array.make m 0;
    t.pos <- Array.make m 0
  end

let query t = Bytes.to_string t.q

let[@inline] is_sep c =
  match c with
  | ' ' | '_' | '-' | '.' | '/' | ':' | ',' | '(' | ')' | '!' | '@' | '#' | '=' | '+' | '\t' -> true
  | _ -> false

let[@inline] is_upper c = let k = Char.code c in k >= 65 && k <= 90
let[@inline] is_lower c = let k = Char.code c in k >= 97 && k <= 122
let[@inline] is_digit c = let k = Char.code c in k >= 48 && k <= 57
let[@inline] imax (a : int) b = if a >= b then a else b
let[@inline] imin (a : int) b = if a <= b then a else b

let[@zero_alloc] bonus c j =
  if j = 0 then b_first
  else begin
    let p = String.unsafe_get c (j - 1) and x = String.unsafe_get c j in
    if is_sep p then (if is_sep x then 0 else b_boundary)
    else if is_lower p && is_upper x then b_camel
    else if is_digit x && not (is_digit p) then b_digit
    else 0
  end

let[@zero_alloc assume] [@inline never] grow t need =
  let n = imax need (2 * Array.length t.sc) in
  t.sc <- Array.make n 0;
  t.bk <- Array.make n 0

let[@zero_alloc] score t c =
  let m = t.m and n = String.length c in
  if m = 0 then 1
  else if m > n then 0
  else begin
    let q = t.q and lo = t.lo and hi = t.hi in
    (* Earliest placement, left to right. *)
    let i = ref 0 and j = ref 0 in
    while !i < m && !j < n do
      if lower (String.unsafe_get c !j) = Bytes.unsafe_get q !i then begin
        Array.unsafe_set lo !i !j;
        incr i
      end;
      incr j
    done;
    if !i < m then 0
    else begin
      (* Latest placement, right to left. It exists, since one does. *)
      let i = ref (m - 1) and j = ref (n - 1) in
      while !i >= 0 do
        if lower (String.unsafe_get c !j) = Bytes.unsafe_get q !i then begin
          Array.unsafe_set hi !i !j;
          decr i
        end;
        decr j
      done;
      if m * n > Array.length t.sc then grow t (m * n);
      let sc = t.sc and bk = t.bk in
      for i = 0 to m - 1 do
        let qi = Bytes.unsafe_get q i and lo_i = Array.unsafe_get lo i and hi_i = Array.unsafe_get hi i in
        let row = i * n in
        if i = 0 then
          for j = lo_i to hi_i do
            if lower (String.unsafe_get c j) = qi then begin
              Array.unsafe_set sc (row + j) (s_match + bonus c j - imin j lead_cap);
              Array.unsafe_set bk (row + j) (-1)
            end
            else Array.unsafe_set sc (row + j) neg
          done
        else begin
          let prow = row - n and plo = Array.unsafe_get lo (i - 1) and phi = Array.unsafe_get hi (i - 1) in
          (* g: best previous-row score at k <= j - 2, less the gap to j. *)
          let g = ref neg and gk = ref (-1) in
          for j = plo + 1 to hi_i do
            if !g > neg then g := !g - gap_ext;
            let k = j - 2 in
            if k >= plo && k <= phi then begin
              let v = Array.unsafe_get sc (prow + k) in
              if v > neg && v - gap_open > !g then begin
                g := v - gap_open;
                gk := k
              end
            end;
            if j >= lo_i then begin
              if lower (String.unsafe_get c j) = qi then begin
                let b = bonus c j in
                let pv = if j - 1 <= phi then Array.unsafe_get sc (prow + j - 1) else neg in
                let cons = if pv > neg then pv + imax b b_consec else neg in
                let gp = if !g > neg then !g + b else neg in
                if cons >= gp && cons > neg then begin
                  Array.unsafe_set sc (row + j) (s_match + cons);
                  Array.unsafe_set bk (row + j) (j - 1)
                end
                else if gp > neg then begin
                  Array.unsafe_set sc (row + j) (s_match + gp);
                  Array.unsafe_set bk (row + j) !gk
                end
                else Array.unsafe_set sc (row + j) neg
              end
              else Array.unsafe_set sc (row + j) neg
            end
          done
        end
      done;
      let last = (m - 1) * n in
      let best = ref neg and bj = ref 0 in
      for j = Array.unsafe_get lo (m - 1) to Array.unsafe_get hi (m - 1) do
        let v = Array.unsafe_get sc (last + j) in
        if v > !best then begin
          best := v;
          bj := j
        end
      done;
      let pos = t.pos and j = ref !bj in
      for i = m - 1 downto 0 do
        Array.unsafe_set pos i !j;
        if i > 0 then j := Array.unsafe_get bk ((i * n) + !j)
      done;
      (* The leftmost placement is the first m characters iff the
         candidate starts with the query. *)
      let s = if Array.unsafe_get lo (m - 1) = m - 1 then !best + b_prefix else !best in
      imax 1 s
    end
  end

let[@zero_alloc] pos t i = Array.get t.pos i
let positions t = Array.sub t.pos 0 t.m

(* ---- Top k: a heap with the worst kept match at the root ---- *)

let[@inline] worse (s1 : int) (l1 : int) (i1 : int) (s2 : int) (l2 : int) (i2 : int) = s1 < s2 || (s1 = s2 && (l1 > l2 || (l1 = l2 && i1 > i2)))

let[@zero_alloc] swap t a b =
  let hs = t.h_s and hl = t.h_l and hi = t.h_i in
  let s = Array.unsafe_get hs a and l = Array.unsafe_get hl a and i = Array.unsafe_get hi a in
  Array.unsafe_set hs a (Array.unsafe_get hs b);
  Array.unsafe_set hl a (Array.unsafe_get hl b);
  Array.unsafe_set hi a (Array.unsafe_get hi b);
  Array.unsafe_set hs b s;
  Array.unsafe_set hl b l;
  Array.unsafe_set hi b i

let[@zero_alloc] w t a b =
  worse (Array.unsafe_get t.h_s a) (Array.unsafe_get t.h_l a) (Array.unsafe_get t.h_i a)
    (Array.unsafe_get t.h_s b) (Array.unsafe_get t.h_l b) (Array.unsafe_get t.h_i b)

let[@zero_alloc] sift_up t i =
  let i = ref i in
  while !i > 0 && w t !i ((!i - 1) / 2) do
    let p = (!i - 1) / 2 in
    swap t !i p;
    i := p
  done

let[@zero_alloc] sift_down t cnt =
  let i = ref 0 and go = ref true in
  while !go do
    let a = (2 * !i) + 1 in
    if a >= cnt then go := false
    else begin
      let c = if a + 1 < cnt && w t (a + 1) a then a + 1 else a in
      if w t c !i then begin
        swap t c !i;
        i := c
      end
      else go := false
    end
  done

let[@zero_alloc] select t (table : string array) n k =
  let cnt = ref 0 in
  for idx = 0 to n - 1 do
    let c = Array.unsafe_get table idx in
    let s = score t c in
    if s > 0 then begin
      let l = String.length c in
      if !cnt < k then begin
        Array.unsafe_set t.h_s !cnt s;
        Array.unsafe_set t.h_l !cnt l;
        Array.unsafe_set t.h_i !cnt idx;
        sift_up t !cnt;
        incr cnt
      end
      else if worse (Array.unsafe_get t.h_s 0) (Array.unsafe_get t.h_l 0) (Array.unsafe_get t.h_i 0) s l idx then begin
        Array.unsafe_set t.h_s 0 s;
        Array.unsafe_set t.h_l 0 l;
        Array.unsafe_set t.h_i 0 idx;
        sift_down t !cnt
      end
    end
  done;
  !cnt

let top t ?n ~k table =
  let n = match n with Some n -> imin n (Array.length table) | None -> Array.length table in
  if k <= 0 then [||]
  else begin
    if Array.length t.h_s < k then begin
      t.h_s <- Array.make k 0;
      t.h_l <- Array.make k 0;
      t.h_i <- Array.make k 0
    end;
    let cnt = select t table n k in
    let out = Array.make cnt 0 in
    for r = cnt - 1 downto 0 do
      out.(r) <- t.h_i.(0);
      swap t 0 r;
      sift_down t r
    done;
    out
  end
