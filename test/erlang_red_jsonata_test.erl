-module(erlang_red_jsonata_test).

-include_lib("eunit/include/eunit.hrl").

compile_to_function_with_string_test() ->
    {ok, Func} = erlang_red_jsonata:compile_to_function("$$.payload"),
    ?assertEqual(5, Func(#{<<"payload">> => 5})),
    ?assertEqual(6, Func(#{<<"payload">> => 6})),
    ?assertEqual(7, Func(#{<<"payload">> => 7})),
    ?assertEqual(8, Func(#{<<"payload">> => 8})),
    ?assertEqual(9, Func(#{<<"payload">> => 9})),
    ?assertEqual(10, Func(#{<<"payload">> => 10})),
    ?assertEqual(11, Func(#{<<"payload">> => 11})).

compile_to_function_with_binary_test() ->
    {ok, Func} = erlang_red_jsonata:compile_to_function(
        <<
            "\n"
            "     $string(\n"
            "         $substring( $pad( $formatBase($$.random * 100000, 16), 4, '0'),0,4) &\n"
            "         $substring( $pad( $formatBase($$.random * 100000, 16), 4, '0'),0,4) &\n"
            "         $substring( $pad( $formatBase($$.random * 100000, 16), 4, '0'),0,4) &\n"
            "         $substring( $pad( $formatBase($$.random * 100000, 16), 4, '0'),0,4)\n"
            "      )\n"
            "    "
        >>
    ),
    ?assertEqual(<<"7a127a127a127a12">>, Func(#{<<"random">> => 5})),
    ?assertEqual(<<"927c927c927c927c">>, Func(#{<<"random">> => 6})),
    ?assertEqual(<<"aae6aae6aae6aae6">>, Func(#{<<"random">> => 7})),
    ?assertEqual(<<"c350c350c350c350">>, Func(#{<<"random">> => 8})),
    ?assertEqual(<<"dbbadbbadbbadbba">>, Func(#{<<"random">> => 9})),
    ?assertEqual(<<"f424f424f424f424">>, Func(#{<<"random">> => 10})),
    ?assertEqual(<<"10c810c810c810c8">>, Func(#{<<"random">> => 11})).

join_operator_test() ->
    ?assertEqual(
        {ok, <<"12">>},
        erlang_red_jsonata:execute(
            "$join($$.payload)",
            #{<<"payload">> => [<<"1">>, "2"]}
        )
    ),
    ?assertEqual(
        {ok, <<"1,2">>},
        erlang_red_jsonata:execute(
            "$join($$.payload, \",\")",
            #{<<"payload">> => [<<"1">>, "2"]}
        )
    ),
    ?assertEqual(
        {ok, <<"1,2">>},
        erlang_red_jsonata:execute(
            "$join([\"1\",\"2\"], \",\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"1,2,3,4,5">>},
        erlang_red_jsonata:execute(
            "$join($erl(\"[1,2,3,4,5]\"), \",\")",
            #{}
        )
    ).

erlang_operator_for_pure_erlang_stanzas_test() ->
    ?assertEqual(
        {ok, {stop, normal}},
        erlang_red_jsonata:execute(
            "$erl(\"{ stop, normal}\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, [1, 2, 3 | d]},
        erlang_red_jsonata:execute(
            "$erl(\"[1,2,3|d]\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, [<<"d">>, <<"e">>]},
        erlang_red_jsonata:execute(
            "$keys($erl(\"#{ d => 1, e => 3 }\"))",
            #{}
        )
    ).

hashmap_use_binary_test() ->
    ?assertEqual(
        {ok, #{
            <<"msg">> => <<" not allowed v for value but ">>,
            <<"status">> => <<"error">>
        }},
        erlang_red_jsonata:execute(
            "{ \"msg\": \" not allowed \" & $$.v & \" but \",\n"
            "                                        \"status\" : \"error\" }",
            #{<<"v">> => <<"v for value">>}
        )
    ).

what_is_null_test() ->
    ?assertEqual(
        {ok, null},
        erlang_red_jsonata:execute(
            "null",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "false",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "true",
            #{}
        )
    ).

type_operator_test() ->
    ?assertEqual(
        {ok, <<"function">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => fun(V) -> V end}
        )
    ),
    ?assertEqual(
        {ok, <<"number">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => 1}
        )
    ),
    ?assertEqual(
        {ok, <<"number">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => 1.1}
        )
    ),
    ?assertEqual(
        {ok, <<"string">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => <<1, 2, 3, 4>>}
        )
    ),
    ?assertEqual(
        {ok, <<"boolean">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => true}
        )
    ),
    ?assertEqual(
        {ok, <<"boolean">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => false}
        )
    ),
    ?assertEqual(
        {ok, <<"null">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => null}
        )
    ),
    ?assertEqual(
        {ok, <<"array">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ),
    ?assertEqual(
        {ok, <<"array">>},
        erlang_red_jsonata:execute(
            "$type($$.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ).
single_function_defintion_test() ->
    ?assertEqual(
        true,
        is_function(
            element(
                2,
                erlang_red_jsonata:execute(
                    "function($v) { $v }",
                    #{}
                )
            )
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "function($v) { $v }(4)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, 5},
        erlang_red_jsonata:execute(
            "function($v) { $v.val }($$.payload)",
            #{<<"payload">> => #{<<"val">> => 5}}
        )
    ).

not_operator_test() ->
    ?assertEqual(
        undefined,
        element(
            1,
            erlang_red_jsonata:execute(
                "$not($$.notdefined)",
                #{}
            )
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$not(false)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "$not(true)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "$not($not(null))",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "$not()",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "$not([1,2,3])",
            #{}
        )
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute(
            "$not({ \"dd\" : \"ee\"})",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$not([])",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$not({})",
            #{}
        )
    ),
    ?assertEqual(
        {undefined, <<"jsonata NaN is undefined">>},
        erlang_red_jsonata:execute(
            "$not(NaN)",
            #{}
        )
    ),
    ?assertEqual(
        {undefined, <<"jsonata undefined result: undefined">>},
        erlang_red_jsonata:execute(
            "$not(undefined)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$not(null)",
            #{}
        )
    ).

match_operator_access_data_test() ->
    ?assertEqual(
        {ok, <<"a">>},
        erlang_red_jsonata:execute(
            "$match($$.payload, /./, 1).match",
            #{<<"payload">> => <<"abcde">>}
        )
    ),
    ?assertEqual(
        {ok, <<"b">>},
        erlang_red_jsonata:execute(
            "$match($$.payload, /./, 2)[1].match",
            #{<<"payload">> => <<"abcde">>}
        )
    ),
    ?assertEqual(
        {ok, <<"e">>},
        erlang_red_jsonata:execute(
            "$match($$.payload, /./, 5)[-1].match",
            #{<<"payload">> => <<"abcde">>}
        )
    ),
    ?assertEqual(
        {ok, <<"d">>},
        erlang_red_jsonata:execute(
            "$match($$.payload, /./, 5)[-2].match",
            #{<<"payload">> => <<"abcde">>}
        )
    ).

match_operator_support_slash_dot_slash_test() ->
    ?assertEqual(
        {ok, [
            #{
                <<"groups">> => [],
                <<"index">> => 0,
                <<"match">> => <<"a">>
            },
            #{
                <<"groups">> => [],
                <<"index">> => 1,
                <<"match">> => <<"b">>
            },
            #{
                <<"groups">> => [],
                <<"index">> => 2,
                <<"match">> => <<"c">>
            },
            #{
                <<"groups">> => [],
                <<"index">> => 3,
                <<"match">> => <<"d">>
            },
            #{
                <<"groups">> => [],
                <<"index">> => 4,
                <<"match">> => <<"e">>
            }
        ]},
        erlang_red_jsonata:execute(
            "$match($$.payload, /./)",
            #{<<"payload">> => <<"abcde">>}
        )
    ),
    ?assertEqual(
        {ok, [
            #{
                <<"groups">> => [],
                <<"index">> => 0,
                <<"match">> => <<"a">>
            },
            #{
                <<"groups">> => [],
                <<"index">> => 5,
                <<"match">> => <<"a">>
            }
        ]},
        erlang_red_jsonata:execute(
            "$match($$.payload, /a/)",
            #{<<"payload">> => <<"abcdea">>}
        )
    ).

match_operator_single_match_test() ->
    ?assertEqual(
        {ok, #{
            <<"groups">> =>
                [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
            <<"index">> => 3,
            <<"match">> => <<"123abc456def">>
        }},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/)",
            #{<<"payload">> => <<"[[[123abc456def]]]">>}
        )
    ),
    ?assertEqual(
        {ok, #{
            <<"groups">> =>
                [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
            <<"index">> => 0,
            <<"match">> => <<"123abc456def">>
        }},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/)",
            #{<<"payload">> => <<"123abc456def]]]">>}
        )
    ),
    ?assertEqual(
        {ok, #{
            <<"groups">> =>
                [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
            <<"index">> => 0,
            <<"match">> => <<"123abc456def">>
        }},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/)",
            #{<<"payload">> => <<"123abc456def">>}
        )
    ).

match_operator_multiple_matches_test() ->
    ?assertEqual(
        {ok, [
            #{
                <<"groups">> =>
                    [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
                <<"index">> => 0,
                <<"match">> => <<"123abc456def">>
            },
            #{
                <<"groups">> =>
                    [<<"789">>, <<"ghi">>, <<"012">>, <<"jkl">>],
                <<"index">> => 15,
                <<"match">> => <<"789ghi012jkl">>
            },
            #{
                <<"groups">> =>
                    [<<"345">>, <<"mno">>, <<"678">>, <<"pqr">>],
                <<"index">> => 30,
                <<"match">> => <<"345mno678pqr">>
            }
        ]},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/)",
            #{
                <<"payload">> =>
                    <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>
            }
        )
    ).

match_operator_multiple_matches_with_limit_test() ->
    ?assertEqual(
        {ok, <<"1a2b">>},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/,1).match",
            #{
                <<"payload">> => <<"1a2b3c">>
            }
        )
    ),

    ?assertEqual(
        {ok, #{
            <<"groups">> =>
                [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
            <<"index">> => 0,
            <<"match">> => <<"123abc456def">>
        }},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, 1)",
            #{
                <<"payload">> =>
                    <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>
            }
        )
    ),

    %% undefined return value is generated when there is no match or no
    %% no result. The corresponding attribute on the msg object isn't defined.
    ?assertEqual(
        undefined,
        element(
            1,
            erlang_red_jsonata:execute(
                "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, 0)",
                #{
                    <<"payload">> =>
                        <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>
                }
            )
        )
    ),

    {exception,
        {error,
            "Invalid JSONata expression: Third argument of match function must evaluate to a positive number",
            _Stacktrace}} =
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, -1)",
            #{
                <<"payload">> =>
                    <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>
            }
        ),

    ?assertEqual(
        {ok, [
            #{
                <<"groups">> =>
                    [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
                <<"index">> => 0,
                <<"match">> => <<"123abc456def">>
            },
            #{
                <<"groups">> =>
                    [<<"789">>, <<"ghi">>, <<"012">>, <<"jkl">>],
                <<"index">> => 15,
                <<"match">> => <<"789ghi012jkl">>
            }
        ]},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, 2)",
            #{
                <<"payload">> =>
                    <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>
            }
        )
    ),

    ?assertEqual(
        {ok, [
            #{
                <<"groups">> =>
                    [<<"123">>, <<"abc">>, <<"456">>, <<"def">>],
                <<"index">> => 0,
                <<"match">> => <<"123abc456def">>
            },
            #{
                <<"groups">> =>
                    [<<"789">>, <<"ghi">>, <<"012">>, <<"jkl">>],
                <<"index">> => 15,
                <<"match">> => <<"789ghi012jkl">>
            }
        ]},
        erlang_red_jsonata:execute(
            "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, $$.limit)",
            #{
                <<"payload">> =>
                    <<"123abc456def|||789ghi012jkl|||345mno678pqr||">>,
                <<"limit">> => <<"2">>
            }
        )
    ),
    %% undefined because no match is found, this will result in the msg variable
    %% that should be assigned this result not to be defined.
    ?assertEqual(
        undefined,
        element(
            1,
            erlang_red_jsonata:execute(
                "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/, $$.limit)",
                #{
                    <<"payload">> => <<"3">>,
                    <<"limit">> => <<"2">>
                }
            )
        )
    ).

flatten_test() ->
    ?assertEqual(
        {ok, [1, 2, 3, 4]},
        erlang_red_jsonata:execute(
            "$flatten($$.payload)",
            #{<<"payload">> => [[1], [2], [3], [4]]}
        )
    ),
    ?assertEqual(
        {ok, [1, 2, 3, 4]},
        erlang_red_jsonata:execute(
            "$flatten([[1],[2],[3],[4]])",
            #{}
        )
    ).

trim_test() ->
    ?assertEqual(
        {ok, <<"abb">>},
        erlang_red_jsonata:execute(
            "$trim($$.payload)",
            #{<<"payload">> => <<"  \t  \nabb   \n">>}
        )
    ),
    ?assertEqual(
        {ok, "abb"},
        erlang_red_jsonata:execute(
            "$trim($$.payload)",
            #{<<"payload">> => "   \nabb   \n"}
        )
    ).
tolist_test() ->
    ?assertEqual(
        {ok, "abb"},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => <<"abb">>}
        )
    ),
    ?assertEqual(
        {ok, "abb"},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => "abb"}
        )
    ),
    ?assertEqual(
        {ok, "12.13"},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => 12.13}
        )
    ),
    ?assertEqual(
        {ok, "12"},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => 12}
        )
    ),
    ?assertEqual(
        {ok, ""},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => ""}
        )
    ),
    ?assertEqual(
        {ok, ""},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => <<"">>}
        )
    ),
    ?assertEqual(
        {ok, ""},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => []}
        )
    ),
    ?assertEqual(
        {ok, [1, 2, 4, 5]},
        erlang_red_jsonata:execute(
            "$toList($$.payload)",
            #{<<"payload">> => [1, 2, 4, 5]}
        )
    ).

pad_test() ->
    ?assertEqual(
        {ok, <<"abb">>},
        erlang_red_jsonata:execute(
            "$pad(\"a\", 3, \"b\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"bba">>},
        erlang_red_jsonata:execute(
            "$pad(\"a\", -3, \"b\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"abbbb">>},
        erlang_red_jsonata:execute(
            "$pad(\"a\", 5, \"b\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"bbbba">>},
        erlang_red_jsonata:execute(
            "$pad(\"a\", -5, \"b\")",
            #{}
        )
    ).

substring_test() ->
    ?assertEqual(
        {ok, <<"abcd">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", 0, 4 )",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"cd1234">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", 2)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"34">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", -2)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"cd1234">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", 2, 6)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"34">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", -2, 2)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"1234">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", -4, 4)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"cd12">>},
        erlang_red_jsonata:execute(
            "$substring(\"abcd1234\", 2, 4)",
            #{}
        )
    ),

    {ok, GeneratedId} =
        erlang_red_jsonata:execute(
            "$substring( $pad( $formatBase($random() * 100000, 16), 4, '0'),0,4) &\n"
            "           $substring( $pad( $formatBase($random() * 100000, 16), 4, '0'),0,4) &\n"
            "           $substring( $pad( $formatBase($random() * 100000, 16), 4, '0'),0,4) &\n"
            "           $substring( $pad( $formatBase($random() * 100000, 16), 4, '0'),0,4)",
            #{}
        ),
    ?assertEqual(16, length(GeneratedId)).

formatbase_functionality_test() ->
    ?assertEqual(
        {ok, <<"feedbabe">>},
        erlang_red_jsonata:execute(
            "$formatBase($$.payload, 16)",
            #{<<"payload">> => 4276992702}
        )
    ),
    ?assertEqual(
        ok,
        element(
            1,
            erlang_red_jsonata:execute(
                "$formatBase($random() * 100000, 16)",
                #{<<"payload">> => 4276992702}
            )
        )
    ).

basesixtyfour_test() ->
    ?assertEqual(
        {ok, <<"ZGRkZGRk">>},
        erlang_red_jsonata:execute(
            "$base64encode(\"dddddd\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"dddddd">>},
        erlang_red_jsonata:execute(
            "$base64decode(\"ZGRkZGRk\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"aGVsbG8gd29ybGQ=">>},
        erlang_red_jsonata:execute(
            "$base64encode($$.payload)",
            #{<<"payload">> => <<"hello world">>}
        )
    ),
    ?assertEqual(
        {ok, <<"hello world">>},
        erlang_red_jsonata:execute(
            "$base64decode($$.payload)",
            #{<<"payload">> => <<"aGVsbG8gd29ybGQ=">>}
        )
    ).

append_functionality_test() ->
    ?assertEqual(
        {ok, [<<1, 2, 3, 4, 5>>, <<23>>, <<"\"">>, <<"-">>]},
        erlang_red_jsonata:execute(
            "$append([$$.payload], $$.array)",
            #{
                <<"payload">> => <<1, 2, 3, 4, 5>>,
                <<"array">> => [<<23>>, <<34>>, <<45>>]
            }
        )
    ),
    ?assertEqual(
        {ok, [<<1, 2, 3, 4, 5>>, <<23>>, [<<"\"">>], <<"-">>]},
        erlang_red_jsonata:execute(
            "$append([$$.payload], $$.array)",
            #{
                <<"payload">> => <<1, 2, 3, 4, 5>>,
                <<"array">> => [<<23>>, [<<34>>], <<45>>]
            }
        )
    ).

distinct_elements_in_list_test() ->
    ?assertEqual(
        {ok, [1, 2, 3, 4]},
        erlang_red_jsonata:execute(
            "$distinct($$.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ),
    ?assertEqual(
        {ok, ["9f07e3399b87b739"]},
        erlang_red_jsonata:execute(
            "$distinct($$.payload)",
            #{
                <<"payload">> => [
                    "9f07e3399b87b739",
                    "9f07e3399b87b739",
                    "9f07e3399b87b739",
                    "9f07e3399b87b739",
                    "9f07e3399b87b739",
                    "9f07e3399b87b739"
                ]
            }
        )
    ).

count_and_length_test() ->
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$count($$.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$count(msg.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$length(msg.payload)",
            #{<<"payload">> => <<1, 2, 3, 4>>}
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$length(msg.payload)",
            #{<<"payload">> => "1234"}
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$length(msg.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ),
    ?assertEqual(
        {ok, 8},
        erlang_red_jsonata:execute(
            "$length(\"1\" & \"d\" & 12 & $$.payload)",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ).

parse_error_test() ->
    ?assertEqual(
        {error, {1, erlang_red_jsonata_parser, ["syntax error before: ", []]}},
        erlang_red_jsonata:execute(
            "$count($$.payload) /* comment",
            #{<<"payload">> => [1, 2, 3, 4]}
        )
    ).

replace_test() ->
    ?assertEqual(
        {ok, "ggkkggkkgg"},
        erlang_red_jsonata:execute(
            "$replace($$.payload,\"rr\",\"gg\")",
            #{<<"payload">> => "rrkkrrkkrr"}
        )
    ),

    %% using 'msg' for the '$$' variable. They are equivalent but '$$' is
    %% preferred.
    ?assertEqual(
        {ok, "ggkkggkkgg"},
        erlang_red_jsonata:execute(
            "$replace(msg.payload,\"rr\",\"gg\")",
            #{<<"payload">> => "rrkkrrkkrr"}
        )
    ).

replace_with_regexp_test() ->
    ?assertEqual(
        {ok, <<"______________________________________">>},
        erlang_red_jsonata:execute(
            "$replace($$.payload,/./,\"_\")",
            #{<<"payload">> => "Screen Shot 2023-09-16 at 21.14.14.png"}
        )
    ),
    ?assertEqual(
        {ok, <<"Screen_Shot_2023-09-16_at_21.14.14.png">>},
        erlang_red_jsonata:execute(
            "$replace($$.payload,/[ \t\r]/,\"_\")",
            #{<<"payload">> => "Screen Shot 2023-09-16 at 21.14.14.png"}
        )
    ),
    ?assertEqual(
        {ok, <<"sadasd_dasd_____asdd__">>},
        erlang_red_jsonata:execute(
            "$replace($$.payload,/[ \t\r]/,\"_\")",
            #{<<"payload">> => "sadasd dasd \t \r asdd \r"}
        )
    ).

%% erlfmt:ignore
multistatement_test() ->
    ?assertEqual(
       {ok, '_underscore'},
       erlang_red_jsonata:execute(
         "$$.payload ; \"string\" ; 123 ; 321.123 ; $$._underscore",
         #{
           <<"payload">> => "rrkkrrkkrr",
           <<"_underscore">> => '_underscore'
          }
        )
    ).

single_expr_test() ->
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$$.payload",
            #{<<"payload">> => 4}
        )
    ),
    ?assertEqual(
        {ok, "string"},
        erlang_red_jsonata:execute(
            "\"string\"",
            #{<<"payload">> => 4}
        )
    ),
    ?assertEqual(
        {ok, 123},
        erlang_red_jsonata:execute(
            "123",
            #{<<"payload">> => 4}
        )
    ),
    ?assertEqual(
        {ok, 123.1},
        erlang_red_jsonata:execute(
            "123.1",
            #{<<"payload">> => 4}
        )
    ).

string_concat_test() ->
    Msg = #{
        <<"payload">> => "world"
    },
    CtP =
        fun
            (global, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$globalContext">>, "only one argument allowed"}
                ]);
            (flow, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$flowContext">>, "only one argument allowed"}
                ]);
            (flow, {one_arg, "ary"}) ->
                [1, 2, 3, 4];
            (flow, {one_arg, _Arg}) ->
                "";
            (global, {one_arg, _Arg}) ->
                ""
        end,

    ?assertEqual(
        {ok, "hello world"},
        erlang_red_jsonata:execute(
            "\"hello\" & \" \" & $$.payload",
            Msg
        )
    ),
    ?assertEqual(
        {ok, "{\"d\":\"d\"}ddd"},
        erlang_red_jsonata:execute(
            "$$.payload & \"ddd\"",
            #{<<"payload">> => #{<<"d">> => <<"d">>}}
        )
    ),
    ?assertEqual(
        {ok,
            "cd / && echo \"commit,author,author_email,date,epoch,message\" ; git log --pretty=format:%H,COMM%anCOMM,COMM%aeCOMM,COMM%aDCOMM,%at,COMM%sCOMM refs/heads/"},
        erlang_red_jsonata:execute(
            "\"cd \" & $flowContext(\"gitbasedir\") & \"/\" & $$.repo & \" && echo \\\"commit,author,author_email,date,epoch,message\\\" ; git log --pretty=format:%H,COMM%anCOMM,COMM%aeCOMM,COMM%aDCOMM,%at,COMM%sCOMM refs/heads/\" & $$.branch",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
        {ok, "hello "},
        erlang_red_jsonata:execute(
            "\"hello\" & \" \" & $$.payload",
            #{}
        )
    ).

%% erlfmt:ignore strings are mismanaged by erlfmt
map_test() ->
    ?assertEqual(
        {ok, #{<<"key">> => <<"hello world this is a list">>}},
        erlang_red_jsonata:execute(
            "{ \"key\": \"hello world this is a list\" }",
            #{}
        )
    ),

    ?assertEqual(
        {ok, #{<<"key">> => value}},
        erlang_red_jsonata:execute(
            "{ key: value }",
            #{}
        )
    ),

    ?assertEqual(
        {ok, #{key => <<"hello world this is an atom">>}},
        erlang_red_jsonata:execute(
            "{ 'key': 'hello world this is an atom' }",
            #{}
        )
    ),

    ?assertEqual(
        {ok, #{<<"key">> => 4}},
        erlang_red_jsonata:execute(
            "{ \"key\": $$.payload }",
            #{<<"payload">> => 4}
        )
    ),

    ?assertEqual(
        {ok, #{integer => 4, float => 12.32}},
        erlang_red_jsonata:execute(
            "{ 'integer': 4, 'float': 12.32 }",
            #{}
        )
    ),

    ?assertEqual(
        {ok, #{<<"key">> => 4, key2 => <<"value two">>}},
        erlang_red_jsonata:execute(
            "{ \"key\": $$.payload, 'key2': 'value two' }",
            #{<<"payload">> => 4}
        )
    ),

    ?assertEqual(
        {ok, #{<<"Location">> => 4, 'CapitalKey' => <<"value two">>,
                                   <<"CapitalKey">> => <<"Binary Key">> }},
        erlang_red_jsonata:execute(
            "{ \"Location\": $$.payload, 'CapitalKey': $$.key2,
                    \"CapitalKey\": \"Binary Key\" }",
            #{ <<"payload">> => 4, <<"key2">> => "value two" }
        )
    ),

    Msg = #{
        <<"payload">> => #{
            <<"key">> => 4,
            <<"key2">> => #{
                <<"key3">> => 3,
                <<"key4">> => #{
                    <<"key5">> => 5
               }
            }
        }
    },

    ?assertEqual(
        {ok, #{<<"key">> => 4, <<"key2">> => 3, <<"key3">> => 5}},
        erlang_red_jsonata:execute(
            "{ \"key\": $$.payload.key,
               \"key2\": $$.payload.key2.key3,
               \"key3\": $$.payload.key2.key4.key5
          }",
            Msg
        )
    ).

%% erlfmt:ignore strings are mismanaged by erlfmt
map_with_string_concat_test() ->
    Msg = #{
        <<"payload">> => #{
            <<"key">> => "4",
            <<"key2">> => #{
                <<"key3">> => "3",
                <<"key4">> => #{
                    <<"key5">> => "5"
               }
            }
        }
    },

    ?assertEqual(
        {ok, #{ <<"key">> => <<"4Hello 3 space 5">> }},
        erlang_red_jsonata:execute(
            "/* commenter there */ { \"key\": $$.payload.key & \"Hello \" &
                   $$.payload.key2.key3 & \" space \" &
                 $$.payload.key2.key4.key5 } /* comment here */",
            Msg
        )
    ).

%% erlfmt:ignore strings are mismanaged by erlfmt
map_with_string_binary_concat_test() ->
    Msg = #{
        <<"payload">> => #{
            <<"key">> => <<"4">>,
            <<"key2">> => #{
                <<"key3">> => <<"3">>,
                <<"key4">> => #{
                    <<"key5">> => <<"5">>
               }
            }
        }
    },

    ?assertEqual(
        {ok, #{ <<"key">> => <<"4Hello 3 space 5">> }},
        erlang_red_jsonata:execute(
            "/* commenter there */ { \"key\": $$.payload.key & \"Hello \" &
                   $$.payload.key2.key3 & \" space \" &
                 $$.payload.key2.key4.key5 } /* comment here */",
            Msg
        )
    ).

%% erlfmt:ignore strings are mismanaged by erlfmt
map_string_concat_with_int_test() ->
    ?assertEqual(
        {ok, "hello  world  1234 10 goodbye  cruel world"},
        erlang_red_jsonata:execute(
         "\"hello \" & \" world \" & \" 1234 \" & 10
                & \" goodbye \" & \" cruel \" & world",
            #{}
        )
    ),

    ?assertEqual(
        {ok, "yet another testhello  world  1234 10 goodbye  cruel world"},
        erlang_red_jsonata:execute(
         "$$.payload & \"hello \" & \" world \" & \" 1234 \" & 10
                & \" goodbye \" & \" cruel \" & world",
            #{<<"payload">> => <<"yet another test">>}
        )
    ).

%%
%% $toString is a ErlangRED special function from converting anything to
%% a binary - a string for all intense purposes in the flow editor. For
%% Erlang a binary for the flow editor a string, hence the name toString
%% which is what the user (of the flow editor) will be using.
tostring_from_anything_test() ->
    ?assertEqual(
        {ok, <<"what">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload)",
            #{<<"payload">> => <<"what">>}
        )
    ),
    ?assertEqual(
        {ok, <<"1753453562674_asd_asd____">>},
        erlang_red_jsonata:execute(
            "$toString(1753453562674 & \"_\" & $replace($$.file.name, /[\r\t\n ]/, \"_\"))",
            #{<<"file">> => #{<<"name">> => "asd asd \t \r"}}
        )
    ),
    ?assertEqual(
        {ok, <<"1753453562674_asd_asd____">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload & \"_\" & $replace($$.file.name, /[\r\t\n ]/, \"_\"))",
            #{
                <<"file">> => #{<<"name">> => "asd asd \t \r"},
                <<"payload">> => 1753453562674
            }
        )
    ),
    ?assertEqual(
        {ok, <<"when">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload)",
            #{<<"payload">> => "when"}
        )
    ),
    ?assertEqual(
        {ok, <<"12131312">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload)",
            #{<<"payload">> => 12131312}
        )
    ),
    ?assertEqual(
        {ok, <<"dddeee">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload & \"eee\")",
            #{<<"payload">> => "ddd"}
        )
    ),
    ?assertEqual(
        {ok, <<"dddeeefff">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload & \"eee\" & \"fff\")",
            #{<<"payload">> => "ddd"}
        )
    ),
    ?assertEqual(
        {ok, <<"{\"d\":\"d\"}">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload)",
            #{<<"payload">> => #{<<"d">> => <<"d">>}}
        )
    ),
    ?assertEqual(
        {ok, <<"12131312.123">>},
        erlang_red_jsonata:execute(
            "$toString($$.payload)",
            #{<<"payload">> => 12131312.123}
        )
    ).

%%
%% algorithmic is purposefully misspelled here. Why? Dunno.
%% erlfmt:ignore
algorithimc_test() ->
    ?assertEqual(
        {ok, 2},
        erlang_red_jsonata:execute(
            "1 + 1",
            #{}
        )
    ),
    ?assertEqual(
        {ok, 40},
        erlang_red_jsonata:execute(
            "$count($$.payload) * 5",
            #{<<"payload">> => [one, two, three, four, five, six, 'and', seven]}
        )
    ),
    ?assertEqual(
        {ok, 440},
        erlang_red_jsonata:execute(
            "$count($$.payload) * 5 * $length($$.str)",
            #{
                <<"payload">> => [one, two, three, four,
                                  five, six, 'and', seven],
                <<"str">> => "onetwothree"
            }
        )
    ),
    ?assertEqual(
        {ok, 38.743},
        erlang_red_jsonata:execute(
            "$$.payload.fuba.dad + 1.2 + 2.3 + $$.payload.name.name
                                                            + 3.243 + 4 * 6",
            #{<<"payload">> => #{<<"fuba">> => #{<<"dad">> => 4},
                                 <<"name">> => #{<<"name">> => 4}}}
        )
    ).

single_quote_string_test() ->
    ?assertEqual(
        {ok, "hello world"},
        erlang_red_jsonata:execute(
            "'hello' & ' ' & 'world'",
            #{}
        )
    ).

%% erlfmt:ignore
name_as_funct_argument_test() ->
    ?assertEqual(
        {ok, #{
            <<"float">> => 1.23,
            <<"key">> => <<"single quote strings">>,
            <<"key2">> => <<"value">>,
            <<"banaint">> => 4
        }},
        erlang_red_jsonata:execute(
            "{ \"key\": $toString('single quote strings'), banaint: 4,
                                   float: 1.23, key2: $toString(value) }",
            #{}
        )
    ).

empty_funct_arguments_with_millis_test() ->
    ?assertEqual(
        {ok, <<"ok">>},
        erlang_red_jsonata:execute(
            "$millis() - $millis(); $string($pauseMillis(1))",
            #{}
        )
    ).

arithmetic_expressions_with_functions_test() ->
    ?assertEqual(
        {ok, 0},
        erlang_red_jsonata:execute(
            "$millis() - $millis()",
            #{}
        )
    ).

empty_funct_arguments_in_expr_test() ->
    ?assertEqual(
        {ok, #{<<"key">> => 0}},
        erlang_red_jsonata:execute(
            "{ key: $millis() - $millis() }",
            #{}
        )
    ).

unsupport_function_test() ->
    ?assertEqual(
        {unsupported, <<"jsonata unsupported function: \"$fromMillis\" - []">>},
        erlang_red_jsonata:execute(
            "1 + $fromMillis()",
            #{}
        )
    ).
now_datestamp_milli_test() ->
    ?assertEqual(
        {ok, <<"2025-07-25T13:35:54.0+00:00">>},
        erlang_red_jsonata:execute(
            "$now(1753450554005)",
            #{}
        )
    ).
now_datestamp_micro_test() ->
    ?assertEqual(
        {ok, <<"2025-07-25T13:56:26.0+00:00">>},
        erlang_red_jsonata:execute(
            "$now(1753451786639490)",
            #{}
        )
    ).
now_datestamp_no_argumenmt_test() ->
    ?assertEqual(
        ok,
        element(
            1,
            erlang_red_jsonata:execute(
                "$now()",
                #{}
            )
        )
    ).
now_datestamp_with_millis_test() ->
    ?assertEqual(
        ok,
        element(
            1,
            erlang_red_jsonata:execute(
                "$now($millis())",
                #{}
            )
        )
    ).

now_datestamp_with_millis_and_ampersand_test() ->
    ?assertEqual(
        {ok, "the time is now 2025-07-25T13:35:54.0+00:00 exactly"},
        erlang_red_jsonata:execute(
            "\"the time is now \" & $now(1753450554005) & \" exactly\"",
            #{}
        )
    ).

now_datestamp_with_timezone_test() ->
    ?assertEqual(
        {unsupported,
            <<"jsonata unsupported function: \"$jsonata_now\" - [1753451786639490,\"UTC\"]">>},
        erlang_red_jsonata:execute(
            "$now(1753451786639490, \"UTC\")",
            #{}
        )
    ).

function_map_with_funct_test() ->
    ?assertEqual(
        {ok, [1, 2, 3]},
        erlang_red_jsonata:execute(
            "$map($$.payload, function ($v) { $v.col } )",
            #{
                <<"payload">> => [
                    #{<<"col">> => 1},
                    #{<<"col">> => 2},
                    #{<<"col">> => 3}
                ]
            }
        )
    ),
    %% ensure that underscore doesn't affect the result.
    ?assertEqual(
        {ok, [3, 2, 1]},
        erlang_red_jsonata:execute(
            "$map($$.payload, function ($v) { $v._msgid } )",
            #{
                <<"payload">> => [
                    #{<<"_msgid">> => 3},
                    #{<<"_msgid">> => 2},
                    #{<<"_msgid">> => 1}
                ]
            }
        )
    ),
    ?assertEqual(
        {ok, ["a", "b", "c"]},
        erlang_red_jsonata:execute(
            "$map($$.payload, function ($v) { $v.col } )",
            #{
                <<"payload">> => [
                    #{<<"col">> => "a"},
                    #{<<"col">> => "b"},
                    #{<<"col">> => "c"}
                ]
            }
        )
    ),
    ?assertEqual(
        {ok, ["a", 2, "c"]},
        erlang_red_jsonata:execute(
            "$map($$.payload, function ($v) { $v.col.value } )",
            #{
                <<"payload">> => [
                    #{<<"col">> => #{<<"value">> => "a"}},
                    #{<<"col">> => #{<<"value">> => 2}},
                    #{<<"col">> => #{<<"value">> => "c"}}
                ]
            }
        )
    ).

function_sum_with_arrays_test() ->
    ?assertEqual(
        {ok, 21},
        erlang_red_jsonata:execute(
            "$sum($$.payload)",
            #{<<"payload">> => [1, 2, 3, 4, 5, 6]}
        )
    ),
    ?assertEqual(
        {ok, 22.1},
        erlang_red_jsonata:execute(
            "$sum($$.payload)",
            #{<<"payload">> => [1, 2, 3.4, 4.2, 5.1, 6.4]}
        )
    ).

function_sum_with_arrays_of_objects_test() ->
    ?assertEqual(
        {ok, 7},
        erlang_red_jsonata:execute(
            "$sum($map($$.payload, function ($v) { $v.col.value } ))",
            #{
                <<"payload">> => [
                    #{<<"col">> => #{<<"value">> => 2}},
                    #{<<"col">> => #{<<"value">> => 2}},
                    #{<<"col">> => #{<<"value">> => 3}}
                ]
            }
        )
    ).

function_map_with_atom_key_test() ->
    ?assertEqual(
        {ok, 7},
        erlang_red_jsonata:execute(
            "$sum($map($$.payload, function ($v) { $v.'_msgid'.\"value\" } ))",
            #{
                <<"payload">> => [
                    #{'_msgid' => #{<<"value">> => 2}},
                    #{'_msgid' => #{<<"value">> => 2}},
                    #{'_msgid' => #{<<"value">> => 3}}
                ]
            }
        )
    ).

array_with_index_test() ->
    ?assertEqual(
        {ok, 1},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[0]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ),
    ?assertEqual(
        {ok, "hello world"},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[1]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ),
    ?assertEqual(
        {ok, 3},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[2]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ),
    ?assertEqual(
        {ok, 3},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[-1]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ),
    ?assertEqual(
        {ok, "hello world"},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[-2]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ),
    ?assertEqual(
        {ok, 1},
        erlang_red_jsonata:execute(
            "$$.payload.key.key[-3]",
            #{
                <<"payload">> => #{
                    <<"key">> => #{<<"key">> => [1, "hello world", 3]}
                }
            }
        )
    ).

split_string_test() ->
    ?assertEqual(
        {ok, ["one", "two", "three", "four"]},
        erlang_red_jsonata:execute(
            "$split($$.payload,\",\")",
            #{<<"payload">> => "one,two,three,four"}
        )
    ),
    ?assertEqual(
        {ok, "71"},
        erlang_red_jsonata:execute(
            "$split($$.payload,\"/\")[-1]",
            #{
                <<"payload">> =>
                    "https://discourse.nodered.org/t/should-debug-nodes-be-capable-of-passing-the-message-forwards/95044/71"
            }
        )
    ),
    ?assertEqual(
        {ok, "95044"},
        erlang_red_jsonata:execute(
            "$split($$.payload,\"/\")[-2]",
            #{
                <<"payload">> =>
                    "https://discourse.nodered.org/t/should-debug-nodes-be-capable-of-passing-the-message-forwards/95044/71"
            }
        )
    ),
    ?assertEqual(
        {ok, "https:"},
        erlang_red_jsonata:execute(
            "$split($$.payload,\"/\")[0]",
            #{
                <<"payload">> =>
                    "https://discourse.nodered.org/t/should-debug-nodes-be-capable-of-passing-the-message-forwards/95044/71"
            }
        )
    ),
    ?assertEqual(
        {ok, "t"},
        erlang_red_jsonata:execute(
            "$split($$.payload,\"/\")[3]",
            #{
                <<"payload">> =>
                    "https://discourse.nodered.org/t/should-debug-nodes-be-capable-of-passing-the-message-forwards/95044/71"
            }
        )
    ),
    ?assertEqual(
        {ok, [
            "t",
            "71",
            "95044",
            "should-debug-nodes-be-capable-of-passing-the-message-forwards"
        ]},
        erlang_red_jsonata:execute(
            "[$split($$.payload,\"/\")[3],$split($$.payload,\"/\")[-1],\n"
            "                 $split($$.payload,\"/\")[-2],$split($$.payload,\"/\")[-3]]",
            #{
                <<"payload">> =>
                    "https://discourse.nodered.org/t/should-debug-nodes-be-capable-of-passing-the-message-forwards/95044/71"
            }
        )
    ).

keys_of_single_maps_test() ->
    ?assertEqual(
        {ok, [<<"one">>, <<"three">>, <<"two">>]},
        erlang_red_jsonata:execute(
            "$sort($keys($$.payload))",
            #{
                <<"payload">> => #{
                    <<"one">> => "one",
                    <<"two">> => "two",
                    <<"three">> => "three"
                }
            }
        )
    ).

random_value_test() ->
    ?assertEqual(
        ok,
        element(
            1,
            erlang_red_jsonata:execute(
                "$random()",
                #{}
            )
        )
    ),
    ?assertEqual(
        ok,
        element(
            1,
            erlang_red_jsonata:execute(
                "\"d: \" & $random() & \" dd \"",
                #{}
            )
        )
    ),

    {ok, Val} = erlang_red_jsonata:execute("$random()", #{}),
    ?assertEqual(true, Val > 0 andalso Val < 1).

modulo_test() ->
    ?assertEqual(
        {ok, 9},
        erlang_red_jsonata:execute(
            "($$.payload + 1 + 2 + 4) % $$.ten",
            #{<<"payload">> => 12, <<"ten">> => 10}
        )
    ),
    ?assertEqual(
        {ok, 2},
        erlang_red_jsonata:execute(
            "($$.currentframe + 1 + 3) % $$.totalframes",
            #{<<"currentframe">> => 12, <<"totalframes">> => 7}
        )
    ),
    ?assertEqual(
        {ok, "two"},
        erlang_red_jsonata:execute(
            "$$.toplookup[$$.counter % 4]",
            #{
                <<"counter">> => 13,
                <<"toplookup">> => ["one", "two", "three", "four"]
            }
        )
    ),
    ?assertEqual(
        {ok, "four"},
        erlang_red_jsonata:execute(
            "$$.toplookup[-$$.counter % 4]",
            #{
                <<"counter">> => 13,
                <<"toplookup">> => ["one", "two", "three", "four"]
            }
        )
    ),
    ?assertEqual(
        {ok, "two"},
        erlang_red_jsonata:execute(
            "$$.toplookup[-$$.counter % $$.rem]",
            #{
                <<"counter">> => 27,
                <<"rem">> => 4,
                <<"toplookup">> => ["one", "two", "three", "four"]
            }
        )
    ),
    ?assertEqual(
        {ok, "four"},
        erlang_red_jsonata:execute(
            "$$.toplookup[$$.counter % $$.rem]",
            #{
                <<"counter">> => 27,
                <<"rem">> => 4,
                <<"toplookup">> => ["one", "two", "three", "four"]
            }
        )
    ).

privdir_test() ->
    %% without an argument, it's assumed to be erlang_red - the application
    %% name.
    ?assertEqual(
        {ok, {error, bad_name}},
        erlang_red_jsonata:execute(
            "$privdir()",
            #{}
        )
    ),
    ?assertEqual(
        {ok, {error, bad_name}},
        erlang_red_jsonata:execute(
            "$privdir(\"string\")",
            #{}
        )
    ),
    %% this is something like:
    %%    "/code/_build/test/lib/erlang_red_jsonata/priv"
    %% i.e. specific to the location of this code base
    {ok, PrivDir} = erlang_red_jsonata:execute(
        "$privdir(erlang_red_jsonata)",
        #{}
    ),

    [<<"priv">>, <<"erlang_red_jsonata">> | _Re] =
        lists:reverse(re:split(PrivDir, element(2, re:compile("/")))),

    %% strings are also valid. Also PrivDir should be the same in the following
    %% two calls, so use the same variable name to ensure that.
    {ok, PrivDir} = erlang_red_jsonata:execute(
        "$privdir(\"erlang_red_jsonata\")",
        #{}
    ),

    %% also allow variables from the message to be used as application name
    ?assertEqual(
        {ok, PrivDir},
        erlang_red_jsonata:execute(
            "$privdir($$.appname)",
            #{<<"appname">> => <<"erlang_red_jsonata">>}
        )
    ),

    %% to a depth of 2
    ?assertEqual(
        {ok, PrivDir},
        erlang_red_jsonata:execute(
            "$privdir($$.app.name)",
            #{<<"app">> => #{<<"name">> => <<"erlang_red_jsonata">>}}
        )
    ),

    ?assertEqual(
        {ok, PrivDir},
        erlang_red_jsonata:execute(
            "$privdir(\"erlang_\" & \"red_\" & \"jsonata\")",
            #{<<"app">> => #{<<"name">> => <<"erlang_red_jsonata">>}}
        )
    ).

exceptions_and_errors_are_captured_test() ->
    {undefined, <<"jsonata undefined key: <<\"payload\">>">>} =
        erlang_red_jsonata:execute(
            "$$.payload",
            #{}
        ),
    {error, {1, erlang_red_jsonata_parser, ["syntax error before: ", []]}} =
        erlang_red_jsonata:execute(
            "$$.payload + ",
            #{<<"payload">> => ""}
        ),
    {error, {1, erlang_red_jsonata_parser, ["syntax error before: ", "'&'"]}} =
        erlang_red_jsonata:execute(
            "$$.payload + & \"\" ",
            #{<<"payload">> => "a"}
        ).

keys_of_list_of_maps_test() ->
    ?assertEqual(
        {ok, [<<"five">>, <<"four">>, <<"one">>, <<"three">>, <<"two">>]},
        erlang_red_jsonata:execute(
            "$sort($keys($$.payload))",
            #{
                <<"payload">> => [
                    #{
                        <<"one">> => "one",
                        <<"two">> => "two",
                        <<"three">> => "three"
                    },
                    #{
                        <<"one">> => "one",
                        <<"two">> => "two",
                        <<"three">> => "three"
                    },
                    #{
                        <<"one">> => "one",
                        <<"two">> => "two",
                        <<"five">> => "five"
                    },
                    #{
                        <<"one">> => "one",
                        <<"two">> => "two",
                        <<"four">> => "four"
                    }
                ]
            }
        )
    ).

complicated_string_concat_test() ->
    ?assertEqual(
        {ok,
            "cd base/repo && echo \"commit,author,author_email,date,epoch,message\" ; git log --pretty=format:%H,\\\"%an\\\",\\\"%ae\\\",\\\"%aD\\\",%at,\\\"%s\\\" refs/heads/branch"},
        erlang_red_jsonata:execute(
            "\"cd \" & $$.gitbasedir & \"/\" & $$.repo & \" && echo \\\"commit,author,author_email,date,epoch,message\\\" ; git log --pretty=format:%H,\\\\\\\"%an\\\\\\\",\\\\\\\"%ae\\\\\\\",\\\\\\\"%aD\\\\\\\",%at,\\\\\\\"%s\\\\\\\" refs/heads/\" & $$.branch ",
            #{
                <<"repo">> => "repo",
                <<"gitbasedir">> => "base",
                <<"branch">> => "branch"
            }
        )
    ).

basic_boolean_operator_test() ->
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "1 < 2",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$boolean(1 < 2)",
            #{}
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "$not($boolean(1 >= 2))",
            #{}
        )
    ).

flow_context_test() ->
    %% flow Contexts are defined but need a context provider for providing
    %% the data they return. This is the content provider but normal that
    %% will come from Erlang-Red as a function that access its context
    %% providers.
    CtP =
        fun
            (global, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$globalContext">>, "only one argument allowed"}
                ]);
            (flow, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$flowContext">>, "only one argument allowed"}
                ]);
            (flow, {one_arg, "name"}) ->
                "banana";
            (global, {one_arg, "fubar"}) ->
                "apples";
            (flow, {one_arg, Arg}) ->
                {unbound_context_key, Arg};
            (global, {one_arg, Arg}) ->
                {unbound_context_key, Arg}
        end,
    %%
    %% Jsonata test stanzas
    ?assertEqual(
        {ok, "hello banana workd"},
        erlang_red_jsonata:execute(
            "\"hello \" & $flowContext('name') & \" workd\"",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
        {ok, "hello apples workd"},
        erlang_red_jsonata:execute(
            "\"hello \" & $globalContext('fubar') & \" workd\"",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
       {ok, "hello  workd"},
        erlang_red_jsonata:execute(
            "\"hello \" & $globalContext('fubar','contextsoutce') & \" workd\"",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
        {ok, {unbound_context_key, "banabab"}},
        erlang_red_jsonata:execute(
            "$globalContext('banabab')",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
        {ok, "hello  workd"},
        erlang_red_jsonata:execute(
            "\"hello \" & $globalContext('banabab') & \" workd\"",
            #{
                '__context_provider' => CtP
            }
        )
    ),
    ?assertEqual(
        {ok, "hello  workd"},
        erlang_red_jsonata:execute(
            "\"hello \" & $flowContext('banabab') & \" workd\"",
            #{}
        )
      ),
    ?assertEqual(
        {unsupported, <<"jsonata unsupported function: \"$flowContext\" - \"context provider not defined\"">>},
        erlang_red_jsonata:execute(
            "$flowContext('banabab')",
            #{}
        )
      ).


lookup_function_test() ->
    ?assertEqual(
        {ok, <<"value">>},
        erlang_red_jsonata:execute(
            "$lookup({ \"name\": \"value\"}, \"name\")",
            #{}
        )
    ),
    ?assertEqual(
        {ok, <<"value">>},
        erlang_red_jsonata:execute(
            "$lookup($$.payload, $$.key)",
            #{
                <<"payload">> => #{
                    <<"name">> => <<"value">>
                },
                <<"key">> => <<"name">>
            }
        )
    ),
    ?assertEqual(
        {ok, <<"value">>},
        erlang_red_jsonata:execute(
            "$lookup($$.payload, $$.key)",
            #{
                <<"payload">> => #{
                    <<"name">> => <<"value">>
                },
                <<"key">> => "name"
            }
        )
    ),
    ?assertEqual(
        {undefined,
            <<"jsonata undefined result: {\"$lookup\",[#{<<\"name\">> => <<\"value\">>},\"notset\"]}">>},
        erlang_red_jsonata:execute(
            "$lookup($$.payload, $$.key)",
            #{
                <<"payload">> => #{
                    <<"name">> => <<"value">>
                },
                <<"key">> => "notset"
            }
        )
    ),
    ?assertEqual(
        {ok, 2},
        erlang_red_jsonata:execute(
            "$lookup( $$.payload, $$.key)",
            #{
                <<"payload">> => #{
                    1 => 2
                },
                <<"key">> => 1
            }
        )
    ),
    ?assertEqual(
        {ok, #{
            <<"msg">> => <<"Flow or flow revision not found ()">>,
            <<"status">> => <<"failed">>
        }},
        erlang_red_jsonata:execute(
            "{ \"status\": \"failed\",  " ++
                "\"msg\": \"Flow or flow revision not found " ++
                "(\" & $lookup($$.req.query, \"v\") & \")\"	}",
            #{}
        )
    ).

boolean_expressions_test() ->
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute("false and true", #{})
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute("false or true", #{})
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute("(false or true) and false", #{})
    ),
    ?assertEqual(
        {error, <<"jsonata badarith in: \"false + 1\"">>},
        erlang_red_jsonata:execute("false + 1", #{})
    ),
    ?assertEqual(
        {error, <<"jsonata badarith in: \"1 + false\"">>},
        erlang_red_jsonata:execute("1 + false", #{})
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute("true > false", #{})
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute("true < false", #{})
    ),
    ?assertEqual(
        {ok, false},
        erlang_red_jsonata:execute("false > true", #{})
    ),
    ?assertEqual(
        {error, <<"jsonata badarith in: \"1 + false - true + 12\"">>},
        erlang_red_jsonata:execute("1 + false - true + 12", #{})
    ),
    ?assertEqual(
        {undefined,
            <<"jsonata undefined result: {\"$lookup\",[\"it's a string\",1]}">>},
        erlang_red_jsonata:execute(
            "$lookup($$.payload, $$.key)",
            #{
                <<"payload">> => "it's a string",
                <<"key">> => 1
            }
        )
    ).

flow_context_with_array_test() ->
    %% flow Contexts are defined but need a context provider for providing
    %% the data they return. This is the content provider but normal that
    %% will come from Erlang-Red as a function that access its context
    %% providers.
    CtP =
        fun
            (global, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$globalContext">>, "only one argument allowed"}
                ]);
            (flow, {two_args, _Name, _CtxName}) ->
                erlang:error(jsonata_unsupported, [
                    {<<"$flowContext">>, "only one argument allowed"}
                ]);
            (flow, {one_arg, "ary"}) ->
                [1, 2, 3, 4];
            (flow, {one_arg, Arg}) ->
                {unbound_context_key, Arg};
            (global, {one_arg, Arg}) ->
                {unbound_context_key, Arg}
        end,
    %%
    %% Jsonata test stanzas
    ?assertEqual(
        {ok, 1},
        erlang_red_jsonata:execute(
            "$flowContext(\"ary\")[$$.parts.index]",
            #{
                '__context_provider' => CtP,
                <<"parts">> => #{
                    <<"index">> => 0
                }
            }
        )
    ),
    ?assertEqual(
        {ok, 4},
        erlang_red_jsonata:execute(
            "$flowContext(\"ary\")[-$$.parts.index]",
            #{
                '__context_provider' => CtP,
                <<"parts">> => #{
                    <<"index">> => 1
                }
            }
        )
    ),
    ?assertEqual(
        {ok, 3},
        erlang_red_jsonata:execute(
            "$flowContext(\"ary\")[-$$.parts.index]",
            #{
                '__context_provider' => CtP,
                <<"parts">> => #{
                    <<"index">> => 2
                }
            }
        )
    ),
    ?assertEqual(
        {ok, -3},
        erlang_red_jsonata:execute(
            "-$flowContext(\"ary\")[-$$.parts.index]",
            #{
                '__context_provider' => CtP,
                <<"parts">> => #{
                    <<"index">> => 2
                }
            }
        )
    ).

flow_context_with_booleans_test() ->
    %% flow Contexts are defined but need a context provider for providing
    %% the data they return. This is the content provider but normal that
    %% will come from Erlang-Red as a function that access its context
    %% providers.
    CtP =
        fun
            (flow, {one_arg, "default_owner"}) ->
                <<"me">>;
            (flow, {one_arg, "default_repo"}) ->
                <<"erlang-red-jsonata">>;
            (flow, {one_arg, "default_branch"}) ->
                <<"main">>
        end,
    %%
    %% Jsonata test stanzas
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "($$.owner = $flowContext(\"default_owner\")) and " ++
                "($$.repo = $flowContext(\"default_repo\")) and " ++
                "($$.branch = $flowContext(\"default_branch\"))",
            #{
                '__context_provider' => CtP,
                <<"owner">> => <<"me">>,
                <<"repo">> => <<"erlang-red-jsonata">>,
                <<"branch">> => <<"main">>
            }
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "($$.owner = $flowContext(\"default_owner\")) and " ++
                "($$.repo = $flowContext(\"default_repo\")) or " ++
                "($$.branch = $flowContext(\"default_branch\"))",
            #{
                '__context_provider' => CtP,
                <<"owner">> => <<"me">>,
                <<"repo">> => <<"erlang-red-jsonata">>,
                <<"branch">> => <<"doesnotmatch">>
            }
        )
    ),
    ?assertEqual(
        {ok, true},
        erlang_red_jsonata:execute(
            "($$.owner = $flowContext(\"default_owner\")) or " ++
                "($$.repo = $flowContext(\"default_repo\")) or " ++
                "($$.branch = $flowContext(\"default_branch\"))",
            #{
                '__context_provider' => CtP,
                <<"owner">> => <<"doesnotmatch">>,
                <<"repo">> => <<"erlang-red-jsonata">>,
                <<"branch">> => <<"doesnotmatch">>
            }
        )
    ).

upper_and_lower_case_test() ->
    ?assertEqual(
        {ok, <<"dddd">>},
        erlang_red_jsonata:execute(
            "$lowercase($$.payload)",
            #{
                <<"payload">> => <<"DDDD">>
            }
        )
    ),
    ?assertEqual(
        {ok, <<"DEDEDEDE">>},
        erlang_red_jsonata:execute(
            "$uppercase($$.payload)",
            #{
                <<"payload">> => <<"DeDeDeDe">>
            }
        )
    ),
    ?assertEqual(
        {ok, <<"dededede">>},
        erlang_red_jsonata:execute(
            "$lowercase($$.payload)",
            #{
                <<"payload">> => <<"DeDeDeDe">>
            }
        )
    ),
    ?assertEqual(
        {ok, "dededede"},
        erlang_red_jsonata:execute(
            "$lowercase($$.payload)",
            #{
                <<"payload">> => "DeDeDeDe"
            }
        )
    ),
    ?assertEqual(
        {ok, "DEDEDEDE"},
        erlang_red_jsonata:execute(
            "$uppercase($$.payload)",
            #{
                <<"payload">> => "DeDeDeDe"
            }
        )
    ).

testing_the_return_empty_on_missing_key_test() ->
    ?assertEqual(
        {ok, <<"0_">>},
        erlang_red_jsonata:execute(
            "$toString(0  & \"_\" & $replace($$.file.name, /[abcd ]/, \"_\"))",
            #{
            }
        )
    ).

number_function_test() ->
    ?assertEqual(
        {ok, 23},
        erlang_red_jsonata:execute(
            "$number(23)",
            #{
            }
        )
      ),
    ?assertEqual(
        {ok, 23},
        erlang_red_jsonata:execute(
            "$number(\"23\")",
            #{
            }
        )
      ),
    ?assertEqual(
        {exception,<<"Invalid JSONata expression: Unable to cast value to a number: \"asasas23\"">>},
        erlang_red_jsonata:execute(
            "$number(\"asasas23\")",
            #{
            }
        )
      ),
    ?assertEqual(
        {ok, 23},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => <<"23">>
            }
        )
      ),
    %% this is not allowed by the original JSONata $number function, it fails
    %% with anything containing a string neither front nor back.
    ?assertEqual(
        {ok, 23},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => <<"23asdsadas">>
            }
        )
      ),
    ?assertEqual(
        {ok,23421.0},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => <<"23.421e3asdsadas">>
            }
        )
      ),
    ?assertEqual(
        {ok,23421.0},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => 23421.0
            }
        )
      ),
    ?assertEqual(
        {ok,23421},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => 23421
            }
        )
      ),
    ?assertEqual(
        {ok,23421},
        erlang_red_jsonata:execute(
            "$number($$.payload)",
            #{
              <<"payload">> => "23421"
            }
        )
      ),
    ?assertEqual(
        {ok,123421},
        erlang_red_jsonata:execute(
            "$number(\"1\" & $$.payload)",
            #{
              <<"payload">> => "23421"
            }
        )
      ),
    ?assertEqual(
        {ok,12342132.12},
        erlang_red_jsonata:execute(
            "$number(\"1\" & $$.payload & \"32.12\")",
            #{
              <<"payload">> => "23421"
            }
        )
      ).
