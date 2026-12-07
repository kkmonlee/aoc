(* wolframscript -file 07.wl *)
(* each location is one complex number x + y I, so every instruction becomes a single linear equation *)
name = LetterCharacter ..;
num  = ("+" | "-" | "") ~~ DigitCharacter ..;
toEq[s_] := First @ StringCases[s, {
    a : name ~~ " is at " ~~ x : num ~~ "," ~~ y : num :> loc[a] == ToExpression[x] + I ToExpression[y],
    a : name ~~ " is " ~~ dx : num ~~ "," ~~ dy : num ~~ " from " ~~ b : name :> loc[a] == loc[b] + ToExpression[dx] + I ToExpression[dy],
    a : name ~~ " is between " ~~ b : name ~~ " and " ~~ c : name :> 2 loc[a] == loc[b] + loc[c]}];

eqs = toEq /@ Select[ReadList["input/input_7.txt", String], StringLength[#] > 0 &];

sol = First @ Quiet @ Solve[eqs, Union @ Cases[eqs, _loc, Infinity]];
show[v_] := StringRiffle[ToString /@ ReIm[loc[v] /. sol], ","];

Print["Part 1: ", show["SHOVEL"]];
Print["Part 2: ", show["X"]];