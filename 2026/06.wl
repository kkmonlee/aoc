(* wolframscript -file 06.wl *)
lines = Select[ReadList["input/input_6.txt", String], StringLength[#] > 0 &];
g = SimpleGraph @ Graph @ Flatten[
      With[{p = ToExpression @ StringSplit[#, {"-", ","}]}, UndirectedEdge[First[p], #] & /@ Rest[p]] & /@ lines];

(* part 2 *)
n = Sqrt[VertexCount[g]];
corners = Select[VertexList[g], VertexDegree[g, #] == 2 &];
c1 = First[corners];
c2 = SelectFirst[corners, GraphDistance[g, c1, #] == n - 1 &];
{d1, d2} = AssociationThread[VertexList[g], GraphDistance[g, #]] & /@ {c1, c2};
pos[v_] := {d1[v] + d2[v] - n + 1, d1[v] - d2[v] + n - 1}/2;

anchors = <|1 -> {47, 30}, 2 -> {29, 59}, 3 -> {56, 35}|>;
orients = DiagonalMatrix[#[[1]]] . #[[2]] & /@ Tuples[{Tuples[{1, -1}, 2], {IdentityMatrix[2], Reverse[IdentityMatrix[2]]}}];
place[m_, v_] := m . pos[v] + anchors[1] - m . pos[1];
m = SelectFirst[orients, Function[o, And @@ KeyValueMap[place[o, #1] == #2 &, anchors]]];

Print["Part 1: ", First @ GraphCenter[g]];
Print["Part 2: ", StringRiffle[ToString /@ place[m, 2026], ","]];