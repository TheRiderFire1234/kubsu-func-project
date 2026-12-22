% TCP-транспорт бота: подключение под именем игрока и обмен строками протокола.
:- module(bot_net,
          [ connect_bot/4,
            send_line/2,
            send_command/2,
            receive_line/2,
            close_bot/1
          ]).

:- use_module(library(error)).
:- use_module(library(readutil)).
:- use_module(library(socket)).
:- use_module(bot_dcg, [serialize_command/2]).

connect_bot(Host0, Port, Name0, bot_connection(Socket, Input, Output)) :-
    host_atom(Host0, Host),
    must_be(between(1, 65535), Port),
    player_name(Name0, Name),
    tcp_socket(Socket),
    catch(connect_streams(Socket, Host, Port, Name, Input, Output),
          Error,
          ( tcp_close_socket(Socket),
            throw(Error)
          )).

connect_streams(Socket, Host, Port, Name, Input, Output) :-
    tcp_connect(Socket, Host:Port),
    tcp_open_socket(Socket, Input, Output),
    set_stream(Input, encoding(utf8)),
    set_stream(Input, newline(posix)),
    set_stream(Output, encoding(utf8)),
    set_stream(Output, newline(posix)),
    format(Output, 'имя ~s~n', [Name]),
    flush_output(Output).

host_atom(Host, Host) :-
    atom(Host),
    !.
host_atom(Host, Atom) :-
    string(Host),
    !,
    atom_string(Atom, Host).
host_atom(Host, _) :-
    type_error(atom_or_string, Host).

player_name(Name0, Name) :-
    text_string(Name0, Name),
    string_codes(Name, Codes),
    length(Codes, Length),
    (   between(1, 24, Length),
        maplist(valid_name_code, Codes)
    ->  true
    ;   domain_error(player_name, Name)
    ).

text_string(Value, Value) :-
    string(Value),
    !.
text_string(Value, String) :-
    atom(Value),
    !,
    atom_string(Value, String).
text_string(Value, _) :-
    type_error(atom_or_string, Value).

valid_name_code(Code) :-
    Code =\= 0'|,
    code_type(Code, graph).

send_line(bot_connection(_, _, _), Line0) :-
    text_string(Line0, Line),
    string_codes(Line, Codes),
    (   memberchk(10, Codes)
    ;   memberchk(13, Codes)
    ),
    !,
    domain_error(single_protocol_line, Line).
send_line(bot_connection(_, _, Output), Line0) :-
    text_string(Line0, Line),
    format(Output, '~s~n', [Line]),
    flush_output(Output).

send_command(Connection, Command) :-
    serialize_command(Command, Lines),
    maplist(send_line(Connection), Lines).

receive_line(bot_connection(_, Input, _), Line) :-
    read_line_to_string(Input, Line).

close_bot(bot_connection(Socket, Input, Output)) :-
    close(Input),
    close(Output),
    tcp_close_socket(Socket).
