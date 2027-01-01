-module(bartmachine_vignette_tests).
-include_lib("eunit/include/eunit.hrl").

%% The vignette, guides/vignette.md (the counterpart of R's vignette): its code, run, and its numbers, compared with R's.
%%
%% The blocks of Erlang of the vignette are read from it and evaluated in its order with erl_eval, the variables of one block being bound in the
%% next, as in the shell. What a block prints must be the output shown under it in the vignette (```text), and every number that it prints must equal,
%% as text, the next of the numbers that the same block of R's vignette printed (bindings/vignette/r_outputs.txt, a block per code block of
%% R/vignettes/bartMachine.Rnw, under "##### line N", named by the comment <!-- R: N --> after the block).
%%
%% The vignette builds a few hundred models, so the test runs only when asked for:
%%
%%     BARTMACHINE_VIGNETTE=1 rebar3 eunit --module=bartmachine_vignette_tests
%%
%% With VIGNETTE_OUTPUTS=<file> it writes the outputs it found there (a block "----- block N" each), for updating the vignette after a change.

root() -> filename:join([filename:dirname(code:which(?MODULE)), "..", "..", "..", "..", ".."]).

repository() ->
    %% rebar3 runs the tests from _build/test/lib/bartmachine/test; the checkout of the repository is above erlang/
    case filelib:is_file(filename:join(["..", "bindings", "vignette", "r_outputs.txt"])) of
        true -> "..";
        false -> filename:join(root(), "..")
    end.

%% the numbers of a text, without the indices of R's vectors and matrices ([1], [1,]) and the digits in names (X1, M_bore)
number_tokens(Text) ->
    Cleaned = re:replace(Text, "\\[\\d*,?\\d*\\]", " ", [unicode, global, {return, list}]),
    case re:run(Cleaned, "(?<![\\w.\\-])-?\\d+(?:\\.\\d+)?(?:[eE][-+]?\\d+)?(?![\\w\\-\\]]|\\.\\w)", [unicode, global, {capture, first, list}]) of
        {match, Found} -> [T || [T] <- Found];
        nomatch -> []
    end.

%% the text with the time of a summary's "built in X secs" (or mins) replaced, as it differs from run to run
mask_build_time(Text) -> re:replace(Text, "built in [0-9.]+ (secs|mins)", "built in TIME", [unicode, global, {return, list}]).

%% a line may have a header without code too (the file lists the blocks again): the block is the header followed by code and outputs
r_tokens(ROutputs, Line) -> number_tokens(mask_build_time(r_output(ROutputs, Line))).

%% the names in an output of R: its strings (a rule of selection as the package names it, "local"), or the values of a factor
r_words(Text) ->
    case re:run(Text, "\"([^\"]+)\"", [unicode, global, {capture, all_but_first, list}]) of
        {match, Found} -> [re:replace(S, "^important_vars_(\\w+)_names$", "\\1", [{return, list}]) || [S] <- Found];
        nomatch ->
            case re:run(Text, "^\\[1\\] (.*)\\nLevels:", [unicode, multiline, {capture, all_but_first, list}]) of
                {match, [Values]} -> string:lexemes(Values, " ");
                nomatch -> []
            end
    end.

%% the names that a block prints; what stands before a colon is a label
printed_words(Text) ->
    case re:run(re:replace(Text, "^[^:\\n]*:", "", [unicode, global, multiline, {return, list}]), "[A-Za-z_]\\w*", [unicode, global, {capture, first, list}]) of
        {match, Found} -> [W || [W] <- Found];
        nomatch -> []
    end.

%% a block that prints no number must print R's names, all of them and in R's order, or R's TRUE
compare_names(Printed, ROutput) ->
    case {string:trim(Printed), string:find(ROutput, "TRUE"), printed_words(Printed), r_words(ROutput)} of
        {"true", Found, _, _} when Found =/= nomatch -> ok;
        {_, _, [_ | _] = Names, Names} -> ok;
        {_, _, Names, RNames} -> {error, {Names, not_the_names, RNames}}
    end.

r_output(ROutputs, Line) ->
    Header = "##### line " ++ integer_to_list(Line) ++ " (",
    case string:find(ROutputs, Header) of
        nomatch -> error({no_block_of_r_at_line, Line});
        Block ->
            [This | _] = string:split(tl(Block), "\n##### line "),
            case string:split(This, "\n----- now\n") of
                [_, Now] -> Now;
                [_] -> r_output(tl(Block), Line)
            end
    end.

%% {Code, Output, RLines} of every block of Erlang of the vignette
blocks(Markdown) ->
    {match, Found} = re:run(Markdown, "^```erlang\\n(.*?)^```\\n(?:```text\\n(.*?)^```\\n)?(?:<!-- R: ([\\d ]+) -->\\n)?",
                            [unicode, global, multiline, dotall, {capture, all_but_first, list}]),
    [case B of
         [Code] -> {Code, "", []};
         [Code, Output] -> {Code, Output, []};
         [Code, Output, Lines] -> {Code, Output, [list_to_integer(L) || L <- string:lexemes(Lines, " ")]}
     end || B <- Found].

%% an io server that collects what it is given
collector(Acc) ->
    receive
        {io_request, From, Ref, Request} ->
            {Reply, More} = io_request(Request),
            From ! {io_reply, Ref, Reply},
            collector([More | Acc]);
        {take, From} ->
            From ! {taken, unicode:characters_to_list(lists:reverse(Acc))},
            collector([])
    end.

io_request({put_chars, Encoding, Chars}) -> {ok, unicode:characters_to_list(Chars, Encoding)};
io_request({put_chars, Chars}) -> {ok, unicode:characters_to_list(Chars)};
io_request({put_chars, Encoding, M, F, A}) -> io_request({put_chars, Encoding, apply(M, F, A)});
io_request({put_chars, M, F, A}) -> io_request({put_chars, apply(M, F, A)});
io_request({requests, Requests}) -> {ok, [element(2, io_request(R)) || R <- Requests]};
io_request(_) -> {{error, request}, []}.

evaluate(Code, Bindings) ->
    {ok, Tokens, _} = erl_scan:string(Code),
    lists:foldl(fun(Exprs, B) ->
                        {ok, Parsed} = erl_parse:parse_exprs(Exprs),
                        {value, _, B2} = erl_eval:exprs(Parsed, B),
                        B2
                end, Bindings, split_at_dots(Tokens, [], [])).

split_at_dots([], [], Done) -> lists:reverse(Done);
split_at_dots([{dot, _} = Dot | Rest], Acc, Done) -> split_at_dots(Rest, [], [lists:reverse([Dot | Acc]) | Done]);
split_at_dots([T | Rest], Acc, Done) -> split_at_dots(Rest, [T | Acc], Done).

compare_numbers(Printed, RTokens) ->
    lists:foldl(fun(_, {error, _} = E) -> E;
                   (T, Rest) ->
                        case lists:dropwhile(fun(R) -> R =/= T end, Rest) of
                            [] -> {error, {T, not_among, Rest}};
                            [_ | After] -> After
                        end
                end, RTokens, number_tokens(Printed)).

tokens_test() ->
    ?assertEqual(["9.48", "-0.5", "1e-05", "4", "4"], number_tokens("[1]  9.48 -0.5 X1 M_bore [2,] 1e-05 (4 chains) 4 cores.")).

vignette_test_() ->
    case os:getenv("BARTMACHINE_VIGNETTE") of
        false -> [];
        _ -> {timeout, 86400, fun run/0}
    end.

run() ->
    Repository = repository(),
    {ok, Page} = file:read_file(filename:join([Repository, "erlang", "guides", "vignette.md"])),
    {ok, ROut} = file:read_file(filename:join([Repository, "bindings", "vignette", "r_outputs.txt"])),
    ROutputs = unicode:characters_to_list(ROut),
    Blocks = blocks(unicode:characters_to_list(Page)),
    %% the blocks run in erlang/, as in a checkout; the figures go to guides/vignette
    {ok, Here} = file:get_cwd(),
    ok = file:set_cwd(filename:join(Repository, "erlang")),
    ok = filelib:ensure_dir("guides/vignette/"),
    Collector = spawn_link(fun() -> collector([]) end),
    Leader = group_leader(),
    Printed = try
                  group_leader(Collector, self()),
                  {_, Outputs} = lists:foldl(fun({Code, _, _}, {Bindings, Acc}) ->
                                                    B = evaluate(Code, Bindings),
                                                    Collector ! {take, self()},
                                                    receive {taken, Text} -> {B, [Text | Acc]} end
                                            end, {erl_eval:new_bindings(), []},
                                            Blocks),
                  lists:reverse(Outputs)
              after
                  group_leader(Leader, self()),
                  file:set_cwd(Here)
              end,
    case os:getenv("VIGNETTE_OUTPUTS") of
        false -> ok;
        File -> ok = file:write_file(File, unicode:characters_to_binary([io_lib:format("----- block ~b~n~ts", [I, T])
                                                                     || {I, T} <- lists:zip(lists:seq(1, length(Printed)), Printed)]))
    end,
    Problems = lists:append(
                 [[{block, I, shown, Shown, printed, Text} || mask_build_time(Text) =/= mask_build_time(Shown)] ++
                  case Lines of
                      [] -> [];
                      _ -> case case number_tokens(mask_build_time(Text)) of
                                     [] -> compare_names(Text, lists:append([r_output(ROutputs, L) ++ "\n" || L <- Lines]));
                                     _ -> compare_numbers(mask_build_time(Text), lists:append([r_tokens(ROutputs, L) || L <- Lines]))
                                 end of
                               {error, Why} -> [{block, I, r_lines, Lines, Why}];
                               _ -> []
                           end
                  end
                  || {I, {_, Shown, Lines}, Text} <- lists:zip3(lists:seq(1, length(Blocks)), Blocks, Printed)]),
    ?assertEqual([], Problems).
