%%% % @noformat

-module(erlang_red_jsonata_parser_test).

-include_lib("eunit/include/eunit.hrl").

%%
%% These tests really only test the use cases I have from JSONata. There
%% basically three usecase for me:
%%
%%   - function calls with msg values as parameters
%%   - creation of JSON objects using msg values
%%   - string concatenation using ampersand operator.
%%
%% therefore these tests cover those use cases.
%%
%% Other uses for JSONata aren't - at time of writing - covered and remain
%% as an exercise for the reader.
%%

foreach_parser_test_() ->
    Tests = [
      {
       hashmap_values_should_become_binary_call,
       "{ \"msg\": \" not allowed \" & $$.v & \" but \",
                                        \"status\" : \"error\" }",
       "fun (Msg) ->
                #{ <<\"msg\">> => any_to_hashvalue(\" not allowed \" ++
                    try
                         any_to_list(maps:get(<<\"v\">>, Msg))
                    catch _:_:_ -> \"\" end ++
                 \" but \"), <<\"status\">> => any_to_hashvalue(\"error\") }
         end."
      },
      {
       attribute_access_after_function_call,
       "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/,1).match",
       "fun (Msg) ->
                 maps:get(<<\"match\">>,
                      jsonata_match(maps:get(<<\"payload\">>,
                           Msg), \"([0-9]+)([a-z]+)([0-9]+)([a-z]+)\", 1))
        end."
      },
      {
       attribute_and_array_access_after_function_call,
       "$match($$.payload, /([0-9]+)([a-z]+)([0-9]+)([a-z]+)/,1)[0].match",
       "fun (Msg) ->
            maps:get(<<\"match\">>, lists:nth(1,
                      jsonata_match(maps:get(<<\"payload\">>, Msg),
                            \"([0-9]+)([a-z]+)([0-9]+)([a-z]+)\", 1)))
        end."
      },
      {
       parse_slash_dot_slash_regexp_for_replace,
       "$replace($$.payload, /./, \"_\")",
       "fun (Msg) ->
               re:replace(maps:get(<<\"payload\">>, Msg), \".\", \"_\",
                   [dotall,dollar_endonly,caseless,global,{return,binary}])
        end."
      },
      {
       parse_slash_dot_slash_regexp_for_match,
       "$match($$.payload, /./, -1)",
       "fun (Msg) ->
           jsonata_match(maps:get(<<\"payload\">>, Msg), \".\", -1)
        end."
      },
      {
       function_uses_atoms,
       "$map( $$.payload, function ($v) { $v.'_msgid' })",
       "fun (Msg) ->
            lists:map(fun(V) -> maps:get('_msgid', V) end,
                                maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
       function_uses_strings,
       "$map( $$.payload, function ($v) { $v.\"_msgid\" })",
       "fun (Msg) ->
               lists:map(fun(V) -> maps:get(<<\"_msgid\">>, V) end,
                                 maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
       function_uses_neither_strings_nor_atoms,
       "$map( $$.payload, function ($v) { $v._msgid })",
       "fun (Msg) ->
              lists:map(fun(V) -> maps:get(<<\"_msgid\">>, V) end,
                         maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
       map_one_key_and_value_test,
       "{ \"key\": $$.payload.key2 }",
       "fun (Msg) -> #{
             <<\"key\">> => any_to_hashvalue(maps:get(<<\"key2\">>,
                    maps:get(<<\"payload\">>, Msg)))
        } end."
      },
      {
       how_long_is_now,
       "$now()",
       "fun (Msg) ->
             jsonata_now()
        end."
      },
      {
       how_long_is_now,
       "$now(1753450554005)",
       "fun (Msg) ->
             jsonata_now(1753450554005)
        end."
      },
      {
       supported_functions,
       "$pad()",
       "fun (Msg) ->
             jsonata_pad()
        end."
      },
      {
       unsupported_functions,
       "$clone()",
       "fun (Msg) ->
             unsupported_clone()
        end."
      },
      {
       funct_simple_key_using_msg_test,
       "$count(msg.payload)",
       "fun (Msg) -> erlang:length(maps:get(<<\"payload\">>, Msg)) end."
      },
      {
       funct_simple_key_test,
       "$count($$.payload)",
       "fun (Msg) -> erlang:length(maps:get(<<\"payload\">>, Msg)) end."
      },
      {
       map_handle_underscore_as_key_value,
       "{ \"val\": $$._payload._key }",
       "fun (Msg) ->
           #{ <<\"val\">> => any_to_hashvalue(maps:get(<<\"_key\">>,
                                      maps:get(<<\"_payload\">>, Msg))) }
        end."
      },
      {
       funct_three_arguments,
       "$replace( $$.context._datafile, \".json\", \".csv\")",
       "fun (Msg) ->
            lists:flatten(string:replace(maps:get(<<\"_datafile\">>,
                          maps:get(<<\"context\">>, Msg)),
                           \".json\", \".csv\", all))
        end."
      },
      {
       replace_spaces_in_file_names,
       "$replace($$.file.name, /[abce ]/, \"_\")",
       "fun (Msg) ->
            re:replace(maps:get(<<\"name\">>, maps:get(<<\"file\">>, Msg)),
                     \"[abce ]\", \"_\",
                    [dotall,dollar_endonly,caseless,global,{return,binary}])
        end."
      },
      {
       to_string_with_ampersand,
       "$toString($$.file.name & \"ddddd\")",
       "fun (Msg) ->
                 jsonata_to_string(try
                       any_to_list(maps:get(<<\"name\">>,
                          maps:get(<<\"file\">>, Msg)))
                       catch _:_:_ -> \"\" end ++ \"ddddd\")
         end."
      },
      {
       funct_replace_with_four_args,
       "$replace( $$.context._datafile, \".json\", \".csv\", 20)",
       "fun (Msg) ->
            lists:flatten(string:replace(maps:get(<<\"_datafile\">>,
                             maps:get(<<\"context\">>, Msg)),
                           \".json\", \".csv\"))
        end."
      },
      {
       funct_with_nested_keys_test,
       "$count($$.payload.key1.key2.key3.key4)",
       "fun (Msg) ->
            erlang:length(maps:get(<<\"key4\">>, maps:get(<<\"key3\">>,
                             maps:get(<<\"key2\">>, maps:get(<<\"key1\">>,
                                maps:get(<<\"payload\">>, Msg))))))
        end."
      },
      {
       remainder_neg_modulo_operator_array,
       "$$.toplookup[-$$.counter % 4]",
       "fun (Msg) ->
            lists:nth(maps:get(<<\"counter\">>, Msg) rem 4,
                       lists:reverse(maps:get(<<\"toplookup\">>, Msg)))
        end."
      },
      {
       remainder_neg_modulo_operator_array_part_two,
       "$$.toplookup[-$$.counter % $$.rem]",
       "fun (Msg) ->
            lists:nth(maps:get(<<\"counter\">>, Msg) rem maps:get(<<\"rem\">>,
                 Msg), lists:reverse(maps:get(<<\"toplookup\">>, Msg)))
        end."
      },
      {
       remainder_modulo_operator_array_part_two,
       "$$.toplookup[$$.counter % $$.rem]",
       "fun (Msg) ->
              lists:nth((maps:get(<<\"counter\">>, Msg) rem
               maps:get(<<\"rem\">>, Msg))+1, maps:get(<<\"toplookup\">>, Msg))
        end."
      },
      {
       remainder_modulo_operator_array,
       "$$.toplookup[$$.counter % 4]",
       "fun (Msg) ->
              lists:nth((maps:get(<<\"counter\">>, Msg) rem 4)+1,
                                      maps:get(<<\"toplookup\">>, Msg))
        end."
      },
      {
       remainder_modulo_operator,
       "($$.payload + 1) % $$.ten",
       "fun (Msg) ->
             (maps:get(<<\"payload\">>, Msg) + 1) rem maps:get(<<\"ten\">>, Msg)
        end."
      },
      {
       remainder_modulo_operator_two_pluses,
       "($$.payload + 1 + 3 + 5) % $$.ten",
       "fun (Msg) ->
             (maps:get(<<\"payload\">>, Msg) + 1 + 3 + 5) rem
                                    maps:get(<<\"ten\">>, Msg)
        end."
      },
      {
       funct_length_with_concat,
       "$length(\"ddd\" & \"dddd\" & \"2222\" & \"2222\")",
       "fun (Msg) ->
            jsonata_length(\"ddd\" ++ \"dddd\" ++ \"2222\" ++ \"2222\")
        end."
      },
      {
       %% 'msg' and '$$' are interchangeable but '$$' is preferred and should
       %% be used in JSONata expressions.
       parser_map_multiple_key_values_test,
       "{ \"key\": msg.payload.key2,
          \"key2\": $$.map.key1.val3,
          \"key3\": msg.map.key2 }",
       "fun (Msg) ->
              #{ <<\"key\">> => any_to_hashvalue(maps:get(<<\"key2\">>,
                            maps:get(<<\"payload\">>, Msg))),
                <<\"key2\">> => any_to_hashvalue(maps:get(<<\"val3\">>,
                                maps:get(<<\"key1\">>,
                                maps:get(<<\"map\">>, Msg)))),
                <<\"key3\">> => any_to_hashvalue(maps:get(<<\"key2\">>,
                                         maps:get(<<\"map\">>, Msg))) }
        end."
      },
      {
       %% 'msg' and '$$' are interchangeable but '$$' is preferred and should
       %% be used in JSONata expressions.
       parser_map_one_key_and_value_with_msg_test,
       "{ \"key\": msg.payload.key2 }",
       "fun (Msg) ->
             #{ <<\"key\">> => any_to_hashvalue(maps:get(<<\"key2\">>,
                                      maps:get(<<\"payload\">>, Msg))) }
        end."
      },
      {
       single_expr_of_various_forms,
       "$$.payload ; \"string\" ; 123 ; 321.123 ; $$._underscore",
       "fun (Msg) ->
            maps:get(<<\"payload\">>, Msg),
            \"string\",
            123, 321.123, maps:get(<<\"_underscore\">>, Msg)
        end."
      },

      {
       to_string_with_two_ampersands,
       "$toString($millis() & \"_\" & $replace($$.file.name, /[abcd ]/, \"_\"))",
       "fun (Msg) ->
               EREDMillis = erlang:system_time(millisecond),
                        jsonata_to_string(try any_to_list(jsonata_millis(EREDMillis)) catch _:_:_ -> \"\" end ++ \"_\" ++ try any_to_list(re:replace(maps:get(<<\"name\">>, maps:get(<<\"file\">>, Msg)), \"[abcd ]\", \"_\", [dotall,dollar_endonly,caseless,global,{return,binary}])) catch _:_:_ -> \"\" end)
        end."
      },

      {
       %% comments have to be statements
       ignore_comments_but_include_expressions,
       "/* comment asd asd */ ; $$.payload ; /* comment asd asd 12 sdsa */",
       "fun (Msg) ->
          maps:get(<<\"payload\">>, Msg)
        end."
      },
      {
       %% comments have to be statements
       ignore_comments_but_include_expressions_2,
       "/* comment asd asd */ ; $$.payload ; /* comment asd asd 12 sdsa */ ;
            $$.fubar",
       "fun (Msg) ->
          maps:get(<<\"payload\">>, Msg), maps:get(<<\"fubar\">>, Msg)
        end."
      },
      {
       %% comments have to be statements
       ignore_comments,
       "/* comment asd asd */",
       "fun (Msg) ->
          Msg
        end."
      },
      {
       string_concatenation,
       "\"one\" & \"two\" & $$.payload",
       "fun (Msg) -> \"one\" ++ \"two\" ++ try any_to_list(maps:get(<<\"payload\">>, Msg)) catch _:_:_ -> \"\" end end."
      },
      {
       string_concatenation_as_key_value_in_map,
       "/* comment to be ignored */ { \"key\" : \"fubar \" & $$.payload }
          /* ignore this comment too */",
       "fun (Msg) ->
               #{ <<\"key\">> => any_to_hashvalue(\"fubar \" ++
                  try
                         any_to_list(maps:get(<<\"payload\">>, Msg))
                   catch _:_:_ -> \"\" end) }
        end."
      },
      {
        string_concat_with_int_and_name,
        "\"hello \" & \" world \" & \" 1234 \" & 10
                & \" goodbye \" & \" cruel \" & world",
        "fun (Msg) ->
            \"hello \" ++ \" world \" ++ \" 1234 \" ++ \"10\" ++
                     \" goodbye \" ++ \" cruel \" ++ any_to_list(world)
        end."
      },
      {
        to_string_functionality,
        "$toString($$.payload)",
        "fun (Msg) ->
           jsonata_to_string(maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
        algorithmic_expressions_basic,
        "1 + 2",
        "fun (Msg) ->
           1 + 2
        end."
      },

      {
        algorithmic_expressions_integer_only,
        "$$.payload.fuba.dad + 1 + 2 + $$.payload.name.name + 3 + 4 * 6",
        "fun (Msg) ->
             maps:get(<<\"dad\">>, maps:get(<<\"fuba\">>,
                            maps:get(<<\"payload\">>, Msg))) + 1 + 2 +
                          maps:get(<<\"name\">>, maps:get(<<\"name\">>,
                                    maps:get(<<\"payload\">>, Msg))) + 3 + 4 * 6
        end."
      },
      {
        algorithmic_expressions_integer_and_float,
        "$$.payload.fuba.dad + 1.2 + 2.3 + $$.payload.name.name + 3.243 + 4 * 6",
        "fun (Msg) ->
               maps:get(<<\"dad\">>, maps:get(<<\"fuba\">>,
                           maps:get(<<\"payload\">>, Msg))) + 1.2 + 2.3 +
                                  maps:get(<<\"name\">>, maps:get(<<\"name\">>,
                    maps:get(<<\"payload\">>, Msg))) + 3.243 + 4 * 6
        end."
      },
      {
        map_support_non_string_key_names,
        "{ \"key\": 'single quote strings', banaint: 4, float: 1.23,
                                                             key2: value }",
        "fun (Msg) ->
             #{ <<\"key\">> => any_to_hashvalue(\"single quote strings\"),
                <<\"banaint\">> => 4, <<\"float\">> => 1.23,
                 <<\"key2\">> => value }
        end."
      },
      {
        functions_with_no_arguments,
        "$millis()",
        "fun (Msg) ->
          EREDMillis = erlang:system_time(millisecond),
                                               jsonata_millis(EREDMillis)
        end."
      },
      {
        pause_millis_function,
        "$pauseMillis(1000)",
        "fun (Msg) ->
          timer:sleep(1000)
        end."
      },
      {
        arithmetic_expressions_as_key_value,
        "{ key: $millis() - $millis() }",
        "fun (Msg) ->
            EREDMillis = erlang:system_time(millisecond),
            #{ <<\"key\">> => any_to_hashvalue(jsonata_millis(EREDMillis) -
                                             jsonata_millis(EREDMillis)) }
        end."
      },
      {
        empty_array,
        "[]",
        "fun (Msg) ->
           []
        end."
      },
      {
        array_with_funct_calls,
        "[ $toString($$.ary), $toString($$.ary2), \"four\"]",
        "fun (Msg) ->
           [jsonata_to_string(maps:get(<<\"ary\">>, Msg)),
                     jsonata_to_string(maps:get(<<\"ary2\">>, Msg)), \"four\"]
        end."
      },
      {
        array_index_access,
        "$$.payload.key.key[2]",
        "fun (Msg) ->
            lists:nth(3, maps:get(<<\"key\">>, maps:get(<<\"key\">>,
                                         maps:get(<<\"payload\">>, Msg))))
        end."
      },
      {
        array_index_access_zero_based_converted,
        "$$.payload.key.key[0]",
        "fun (Msg) ->
            lists:nth(1, maps:get(<<\"key\">>, maps:get(<<\"key\">>,
                                             maps:get(<<\"payload\">>, Msg))))
        end."
      },
      {
        array_index_access_negative_based_from_the_back,
        "$$.payload.key.key[-1]",
        "fun (Msg) ->
            lists:nth(1, lists:reverse(maps:get(<<\"key\">>,
                 maps:get(<<\"key\">>, maps:get(<<\"payload\">>, Msg)))))
        end."
      },
      {
        function_definition_as_argument,
        "$sum($map($$.payload, function($v) { $v.col2 }))",
        "fun (Msg) ->
            lists:sum(lists:map(fun(V) -> maps:get(<<\"col2\">>, V) end,
                                               maps:get(<<\"payload\">>, Msg)))
         end."
      },
      {
        function_sum_of_array,
        "$sum($$.payload)",
        "fun (Msg) ->
            lists:sum(maps:get(<<\"payload\">>, Msg))
         end."
      },
      {
        function_map_of_objects,
        "$map($$.payload, function($r) { $r.attr })",
        "fun (Msg) ->
            lists:map(fun(V) -> maps:get(<<\"attr\">>, V) end,
                                        maps:get(<<\"payload\">>, Msg))
         end."
      },
      {
        function_keys_of_objects,
        "$keys($$.payload)",
        "fun (Msg) ->
             jsonata_keys(maps:get(<<\"payload\">>, Msg))
         end."
      },
      {
        function_split_of_strings,
        "$count($split($$.payload))",
        "fun (Msg) ->
            erlang:length(jsonata_split(maps:get(<<\"payload\">>, Msg)))
         end."
      },
      {
        capital_letter_key_names_in_quotes,
        "{ 'Location' : 'value', \"Location\": \"VLAUE\" }",
        "fun (Msg) ->
              #{ 'Location' => any_to_hashvalue(\"value\"),
                      <<\"Location\">> => any_to_hashvalue(\"VLAUE\") }
        end."
      },
      {
        array_with_content,
        "[1, 2, \"asdasd\", $$.payload]",
        "fun (Msg) ->
           [1, 2, \"asdasd\", maps:get(<<\"payload\">>, Msg)]
        end."
      },
      {
        random_function,
        "$random()",
        "fun (Msg) ->
            rand:uniform()
        end."
      },
      {
        privdir_function_no_args,
        "$privdir()",
        "fun (Msg) ->
           code:priv_dir(erlang_red)
        end."
      },
      {
        privdir_function_name_arg,
        "$privdir(ind)",
        "fun (Msg) ->
           jsonata_priv_dir(ind)
        end."
      },
      {
        privdir_function_string_arg,
        "$privdir(\"ind\")",
        "fun (Msg) ->
           code:priv_dir(list_to_atom(\"ind\"))
        end."
      },
      {
        privdir_function_variable_access_arg,
        "$privdir($$.app.name)",
        "fun (Msg) ->
           jsonata_priv_dir(maps:get(<<\"name\">>, maps:get(<<\"app\">>, Msg)))
        end."
      },
      {
        privdir_succeeds_with_expressions,
        "$privdir(\"ddd\" & \"ddd\" & \"ddd\")",
        "fun (Msg) ->
              jsonata_priv_dir(\"ddd\" ++ \"ddd\" ++ \"ddd\")
        end."
      },
      {
        top_level_function_definition,
        "function($v) { $v }",
        "fun (Msg) ->
              fun(V) -> V end
        end."
      },
      {
        erl_operator_random_erlang_code,
        "$erl(\"{ stop, normal }\")",
        "fun (Msg) ->
              { stop, normal }
        end."
      },
      {
        concat_hash_with_string,
        "$$.payload & \"ddd\"",
        "fun (Msg) ->
                try
                    any_to_list(maps:get(<<\"payload\">>, Msg))
                 catch _:_:_ -> \"\" end ++ \"ddd\"
         end."
      },
      {
        function_is_legal_attribute_name,
        "$$.function",
        "fun (Msg) ->
            maps:get(<<\"function\">>, Msg)
        end."
      },
      {
        map_with_function_and_underscore_variable_name_as_list,
        "$map($$.payload, function($v) { $v[\"_msgid\"] })",
        "fun (Msg) ->
            lists:map(fun(V) -> maps:get(\"_msgid\", V) end,
                      maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
        map_with_function_and_underscore_variable_name_as_atom,
        "$map($$.payload, function($v) { $v['_msgid'] })",
        "fun (Msg) ->
            lists:map(fun(V) -> maps:get('_msgid', V) end,
                      maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
        map_with_function_and_underscore_variable_name_as_binary,
        "$map($$.payload, function($v) { $v._msgid })",
        "fun (Msg) ->
            lists:map(fun(V) -> maps:get(<<\"_msgid\">>, V) end,
                      maps:get(<<\"payload\">>, Msg))
        end."
      },
      {
        hash_with_string_concat,
        "{\"Key\": msg.para & \"/string/path\" & msg.branch }",
        "fun (Msg) ->
                 #{ <<\"Key\">> => any_to_hashvalue(try
                       any_to_list(maps:get(<<\"para\">>, Msg))
                 catch _:_:_ -> \"\" end ++
                \"/string/path\" ++ try
                              any_to_list(maps:get(<<\"branch\">>, Msg))
                     catch _:_:_ -> \"\" end) }
         end."
      },
      {
        escapes_in_string_concat,
          "\"cd \" & $flowContext(\"gitbasedir\") & \"/\" & $$.repo & \" && echo \\\"commit,author,author_email,date,epoch,message\\\" ; git log --pretty=format:%H,\\\\\\\"%an\\\\\\\",\\\\\\\"%ae\\\\\\\",\\\\\\\"%aD\\\\\\\",%at,\\\\\\\"%s\\\\\\\" refs/heads/\" & $$.branch ",
          "fun (Msg) -> \"cd \" ++ try any_to_list(get_from_context(flow, Msg, \"gitbasedir\")) catch _:_:_ -> \"\" end ++ \"/\" ++ try any_to_list(maps:get(<<\"repo\">>, Msg)) catch _:_:_ -> \"\" end ++ \" && echo \\\"commit,author,author_email,date,epoch,message\\\" ; git log --pretty=format:%H,\\\\\\\"%an\\\\\\\",\\\\\\\"%ae\\\\\\\",\\\\\\\"%aD\\\\\\\",%at,\\\\\\\"%s\\\\\\\" refs/heads/\" ++ try any_to_list(maps:get(<<\"branch\">>, Msg)) catch _:_:_ -> \"\" end end."
      },
      {
        flow_context_handler_as_string_concat,
        "\"hello \" & $flowContext('name') & \" workd\"",
        "fun (Msg) -> \"hello \" ++ try any_to_list(get_from_context(flow, Msg, \"name\")) catch _:_:_ -> \"\" end ++ \" workd\" end."
      },
      {
        flow_context_handler,
        "$flowContext(\"name\")",
        "fun (Msg) -> get_from_context(flow, Msg, \"name\") end."
      },
      {
        logic_expressions,
        "1 > 2",
        "fun (Msg) -> 1 > 2 end."
      },
      {
        logic_expressions_convert_gt_eq_lt_eq_eq,
        "( 1 >= 2 ) >= ( 3 = 4 )",
        "fun (Msg) -> (1 >= 2) >= (3 == 4) end."
      },
      {
        logic_expressions_with_variables,
        "$$.payload < 4",
        "fun (Msg) -> maps:get(<<\"payload\">>, Msg) < 4 end."
      },
      {
        logic_expressions_with_flow_context,
        "$flowContext(\"fubar\") < 4",
        "fun (Msg) -> get_from_context(flow, Msg, \"fubar\") < 4 end."
      },
      {
        logic_expressions_as_function_args,
        "$boolean(1 < 2)",
        "fun (Msg) -> jsonata_boolean(1 < 2) end."
      },
      {
        logic_expressions_as_function_args,
        "$$.not_defined = \"\"",
        "fun (Msg) -> maps:get(<<\"not_defined\">>, Msg) == \"\" end."
      },
      {
        context_as_array_indexed,
        "$flowContext(\"ary\")[$$.parts.index]",
        "fun (Msg) ->
               lists:nth(maps:get(<<\"index\">>, maps:get(<<\"parts\">>,
                    Msg)) + 1, get_from_context(flow, Msg, \"ary\"))
         end."
      },
      {
        context_as_array_negative_indexed,
        "$flowContext(\"ary\")[-$$.parts.index]",
        "fun (Msg) ->
            lists:nth(maps:get(<<\"index\">>, maps:get(<<\"parts\">>, Msg)),
               lists:reverse(get_from_context(flow, Msg, \"ary\")))
         end."
      },
      {
        context_as_array_negative_indexed_and_negative_value,
        "-$flowContext(\"ary\")[-$$.parts.index]",
        "fun (Msg) ->
                    -lists:nth(maps:get(<<\"index\">>,
                         maps:get(<<\"parts\">>, Msg)),
                     lists:reverse(get_from_context(flow, Msg, \"ary\")))
         end."
      },
      {
        negative_flow_context,
        "-$flowContext(\"value\")",
        "fun (Msg) -> -get_from_context(flow, Msg, \"value\") end."
      },
      {
        single_number_stanza,
        "1",
        "fun (Msg) -> 1 end."
      },
      {
        and_with_flow_context,
        "($$.owner = $flowContext(\"default_owner\")) and ($$.repo = $flowContext(\"default_repo\")) and ($$.branch = $flowContext(\"default_branch\"))",
        "fun (Msg) ->
                     (maps:get(<<\"owner\">>, Msg) == get_from_context(flow,
                              Msg, \"default_owner\")) and (maps:get(<<\"repo\">>, Msg) ==
                   get_from_context(flow, Msg, \"default_repo\")) and
                          (maps:get(<<\"branch\">>, Msg) ==
                       get_from_context(flow, Msg, \"default_branch\"))
         end."
      },
      {
        and_with_booleans,
        "true and false",
        "fun (Msg) -> true and false end."
      },
      {
        and_with_booleans_and_brackets,
        "(true and false) or false",
        "fun (Msg) -> (true and false) or false end."
      },
      {
        and_with_booleans_and_brackets,
        "(1 + 5) - 10",
        "fun (Msg) -> (1 + 5) - 10 end."
      },
      {
        and_with_booleans_and_brackets,
        "1 + false - true + 12",
        "fun (Msg) -> 1 + false - true + 12 end."
      },
      {
        and_with_greater_than,
        "false > true",
        "fun (Msg) -> false > true end."
      },
      {
        lowercase_operator,
        "$lowercase($$.payload)",
        "fun (Msg) -> string:lowercase(maps:get(<<\"payload\">>, Msg)) end."
      },
      {
        uppercase_operator,
        "$uppercase($$.payload)",
        "fun (Msg) -> string:uppercase(maps:get(<<\"payload\">>, Msg)) end."
      },
      {
        concat_operator,
        "\"asdasd\" & $$.payload",
        "fun (Msg) ->
                    \"asdasd\" ++ try
                    any_to_list(maps:get(<<\"payload\">>, Msg))
                catch _:_:_ -> \"\" end
         end."
      },
      {
        lookup_function_stanza_with_flow_context,
        "$lookup($flowContext(\"email_lookup\"), "++
                 "$flowContext(\"default_owner\") )",
        "fun (Msg) ->
                 jsonata_lookup(get_from_context(flow, Msg, \"email_lookup\"),
                         get_from_context(flow, Msg, \"default_owner\"))
         end."
      },
      {
        lookup_function_stanza_with_flow_context_all_included,
        "$lookup({ \"name\": \"value\"}, \"name\")",
        "fun (Msg) ->
                  jsonata_lookup(#{ <<\"name\">> =>
                       any_to_hashvalue(\"value\") }, \"name\")
         end."
      },
      {
        lookup_function_as_string_concat_in_hash,
        "{ \"status\": \"failed\",  " ++
           "\"msg\": \"Flow or flow revision not found " ++
           "(\" & $lookup($$.req.query, \"v\") & \")\"	}",
        "fun (Msg) ->
                 #{ <<\"status\">> => any_to_hashvalue(\"failed\"),
             <<\"msg\">> =>
                  any_to_hashvalue(\"Flow or flow revision not found (\" ++
                     try any_to_list(jsonata_lookup(maps:get(<<\"query\">>,
                      maps:get(<<\"req\">>, Msg)), \"v\"))
                        catch _:_:_ -> \"\" end ++ \")\") } end."
      },
      {
        number_with_string,
        "$number(\"23\")",
        "fun (Msg) -> jsonata_number(\"23\") end."
      }
     ],

    TestList = [{
      atom_to_binary(TestCaseName),
      timeout,5, fun() ->
                         {ok, Tokens, _} =
                             erlang_red_jsonata_leex:string(SrcString),

                         {ok, Result} = erlang_red_jsonata_parser:parse(Tokens),

                         ResultStringRmSpace = list_to_binary(
                                                 re:replace(ResultString,
                                                            "\\s+", " ",
                                                            [global])
                                                ),

                         ?assertEqual(ResultStringRmSpace, Result)
                 end
                } || {TestCaseName, SrcString, ResultString} <- Tests],
    {inparallel, TestList}.
