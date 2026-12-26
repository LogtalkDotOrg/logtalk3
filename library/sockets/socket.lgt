%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%
%  This file is part of Logtalk <https://logtalk.org/>
%  SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
%  SPDX-License-Identifier: Apache-2.0
%
%  Licensed under the Apache License, Version 2.0 (the "License");
%  you may not use this file except in compliance with the License.
%  You may obtain a copy of the License at
%
%      http://www.apache.org/licenses/LICENSE-2.0
%
%  Unless required by applicable law or agreed to in writing, software
%  distributed under the License is distributed on an "AS IS" BASIS,
%  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%  See the License for the specific language governing permissions and
%  limitations under the License.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



:- if(current_logtalk_flag(prolog_dialect, ciao)).
	:- use_module(library(sockets)).
	:- use_module(engine(stream_basic)).
:- elif(current_logtalk_flag(prolog_dialect, sicstus)).
	:- use_module(library(sockets), []).
:- elif(current_logtalk_flag(prolog_dialect, shumway)).
	:- use_module(library(sockets), []).
:- elif(current_logtalk_flag(prolog_dialect, swi)).
	:- use_module(library(socket), []).
:- elif(current_logtalk_flag(prolog_dialect, trealla)).
	:- use_module(library(sockets), []).
:- endif.


:- object(socket,
	imports(options)).

	:- info([
		version is 0:15:0,
		author is 'Paulo Moura',
		date is 2026-12-25,
		comment is 'Portable abstraction over TCP sockets. Provides a high-level API for client and server socket operations that works with selected backend Prolog systems.',
		remarks is [
			'Supported backends' - 'Ciao Prolog, ECLiPSe, GNU Prolog, SICStus Prolog, Shumway Prolog, SWI-Prolog, Trealla Prolog, and XVM.',
			'Design rationale' - 'Some backends (notably SICStus Prolog) do not provide low-level socket creation predicates that can be separated from binding or connecting. This library therefore provides a higher-level API with ``client_open/5`` and ``server_open/3`` that abstracts over these differences.',
			'Stream handling' - 'Predicates ``client_open/5`` and ``server_accept/5`` return separate input and output streams opened in binary mode. For backends where the same stream is used for bidirectional communication, the same stream handle is returned in both arguments. Use standard stream predicates (``put_byte/2``, ``get_byte/2``, ``read/2``, ``write/2``, etc.) to communicate.',
			'Options' - 'Currently options are only defined for the ``server_open/3`` predicate. This is expected to change in future versions for the other predicates that have an options argument.'
		]
	]).

	% Client predicates

	:- public(client_open/5).
	:- mode(client_open(+atom, +integer, --stream, --stream, +list), one_or_error).
	:- info(client_open/5, [
		comment is 'Opens a client connection to the specified host and port using the given options. Returns separate input and output streams for bidirectional communication. The streams are opened by default in binary mode.',
		argnames is ['Host', 'Port', 'InputStream', 'OutputStream', 'Options'],
		exceptions is [
			'Connection refused or host not found' - socket_error('Error')
		],
		remarks is [
			'Option ``type(binary)``' - 'Open the streams in binary mode. This is the default.',
			'Option ``type(text)``' - 'Open the streams in text mode.'
		]
	]).

	:- public(client_open/4).
	:- mode(client_open(+atom, +integer, --stream, --stream), one_or_error).
	:- info(client_open/4, [
		comment is 'Opens a client connection to the specified host and port using default options. Returns separate input and output streams for bidirectional communication. The streams are opened in binary mode.',
		argnames is ['Host', 'Port', 'InputStream', 'OutputStream'],
		exceptions is [
			'Connection refused or host not found' - socket_error('Error')
		]
	]).

	% Server predicates

	:- public(server_open/4).
	:- mode(server_open(+atom, ?integer, --compound, +list), one_or_error).
	:- info(server_open/4, [
		comment is 'Opens a server socket bound to the specified host and port using the given options. If ``Port`` is a variable, binds to an available port and unifies ``Port`` with the port number. Returns a ``ServerSocket`` handle to use with ``server_accept/4``. The default backlog (queue length) for pending connections is 5. Use the option ``backlog(N)`` to override. This option is not supported and thus ignored by the SICStus Prolog and Trealla Prolog backends.',
		argnames is ['Host', 'Port', 'ServerSocket', 'Options'],
		exceptions is [
			'Port already in use' - socket_error('Error')
		]
	]).

	:- public(server_open/3).
	:- mode(server_open(?integer, --compound, +list), one_or_error).
	:- info(server_open/3, [
		comment is 'Opens a server socket bound to the specified port using the given options. If ``Port`` is a variable, binds to an available port and unifies ``Port`` with the port number. Returns a ``ServerSocket`` handle to use with ``server_accept/4``. The default backlog (queue length) for pending connections is 5. Use the option ``backlog(N)`` to override. This option is not supported and thus ignored by the SICStus Prolog and Trealla Prolog backends.',
		argnames is ['Port', 'ServerSocket', 'Options'],
		exceptions is [
			'Port already in use' - socket_error('Error')
		]
	]).

	:- public(server_open/2).
	:- mode(server_open(?integer, --compound), one_or_error).
	:- info(server_open/2, [
		comment is 'Opens a server socket bound to the specified port using default options. If ``Port`` is a variable, binds to an available port and unifies ``Port`` with the port number. Returns a ``ServerSocket`` handle to use with ``server_accept/4``. The default backlog (queue length) for pending connections is 5.',
		argnames is ['Port', 'ServerSocket'],
		exceptions is [
			'Port already in use' - socket_error('Error')
		]
	]).

	:- public(server_accept/5).
	:- mode(server_accept(+compound, --stream, --stream, --compound, +list), one_or_error).
	:- info(server_accept/5, [
		comment is 'Accepts an incoming connection on the server socket, blocking until a client connects, using the given options. Returns separate input and output streams for bidirectional communication and client information as ``client(Host, Port)`` or ``client(Address)`` depending on backend. The streams are opened by default in binary mode.',
		argnames is ['ServerSocket', 'InputStream', 'OutputStream', 'ClientInfo', 'Options'],
		exceptions is [
			'Invalid server socket' - socket_error('Error')
		],
		remarks is [
			'Option ``type(binary)``' - 'Open the streams in binary mode. This is the default.',
			'Option ``type(text)``' - 'Open the streams in text mode.'
		]
	]).

	:- public(server_accept/4).
	:- mode(server_accept(+compound, --stream, --stream, --compound), one_or_error).
	:- info(server_accept/4, [
		comment is 'Accepts an incoming connection on the server socket, blocking until a client connects, using default options. Returns separate input and output streams for bidirectional communication and client information as ``client(Host, Port)`` or ``client(Address)`` depending on backend. The streams are opened in binary mode.',
		argnames is ['ServerSocket', 'InputStream', 'OutputStream', 'ClientInfo'],
		exceptions is [
			'Invalid server socket' - socket_error('Error')
		]
	]).

	:- public(server_close/1).
	:- mode(server_close(+compound), one_or_error).
	:- info(server_close/1, [
		comment is 'Closes a server socket.',
		argnames is ['ServerSocket']
	]).

	% Common predicates

	:- public(close/2).
	:- mode(close(+stream, +stream), one_or_error).
	:- info(close/2, [
		comment is 'Closes a client or accepted connection by closing both the input and output streams. If the same stream is used for both, it is closed only once.',
		argnames is ['InputStream', 'OutputStream'],
		exceptions is [
			'Error when trying to close the socket streams' - socket_error('Error')
		]
	]).

	:- public(current_host/1).
	:- mode(current_host(-atom), one_or_error).
	:- info(current_host/1, [
		comment is 'Returns the host name of the current machine.',
		argnames is ['Host'],
		exceptions is [
			'Error when trying to get the current host name' - socket_error('Error')
		]
	]).

	client_open(Host, Port, InputStream, OutputStream, UserOptions) :-
		context(Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		catch(
			client_open_(Host, Port, InputStream, OutputStream, Options),
			Error,
			throw(error(socket_error(Error), Context))
		).

	client_open(Host, Port, InputStream, OutputStream) :-
		client_open(Host, Port, InputStream, OutputStream, []).

	server_open(Host, Port, ServerSocket, UserOptions) :-
		context(Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		catch(
			server_open_(Host, Port, ServerSocket, Options),
			Error,
			throw(error(socket_error(Error), Context))
		).

	server_open(Port, ServerSocket, UserOptions) :-
		context(Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		catch(
			server_open_(Port, ServerSocket, Options),
			Error,
			throw(error(socket_error(Error), Context))
		).

	server_open(Port, ServerSocket) :-
		server_open(Port, ServerSocket, []).

	server_accept(ServerSocket, InputStream, OutputStream, ClientInfo, UserOptions) :-
		context(Context),
		^^check_options(UserOptions),
		^^merge_options(UserOptions, Options),
		catch(
			server_accept_(ServerSocket, InputStream, OutputStream, ClientInfo, Options),
			Error,
			throw(error(socket_error(Error), Context))
		).

	server_accept(ServerSocket, InputStream, OutputStream, ClientInfo) :-
		server_accept(ServerSocket, InputStream, OutputStream, ClientInfo, []).

	server_close(ServerSocket) :-
		context(Context),
		catch(
			server_close_(ServerSocket),
			Error,
			throw(error(socket_error(Error), Context))
		).

	close(Input, Output) :-
		context(Context),
		catch(
			(	Input == Output ->
				close(Input)
			;	close(Output),
				close(Input)
			),
			Error,
			throw(error(socket_error(Error), Context))
		).

	current_host(Host) :-
		context(Context),
		catch(
			current_host_(Host),
			Error,
			throw(error(socket_error(Error), Context))
		).

	default_option(backlog(5)).
	default_option(type(binary)).

	valid_option(backlog(N)) :-
		integer(N),
		N > 0.
	valid_option(type(Type)) :-
		once((Type == binary; Type == text)).

	:- set_logtalk_flag(portability, silent).

	% Backend Prolog compiler dependent implementations

	:- if(current_logtalk_flag(prolog_dialect, eclipse)).

	% ECLiPSe: socket/2 for creation, then bind, listen, etc.

	:- uses(list, [
		member/2
	]).

	client_open_(Host, Port, Socket, Socket, Options) :-
		{socket(internet, stream, Socket)},
		{connect(Socket, Host/Port)},
		(	member(type(binary), Options) ->
			set_stream_property(Socket, encoding, octet)
		;	true
		).

	server_open_(Host, Port, server_socket(Socket, Host:Port), Options) :-
		memberchk(backlog(N), Options),
		{socket(internet, stream, Socket)},
		{bind(Socket, Host/Port)},
		{listen(Socket, N)}.

	server_open_(Port, server_socket(Socket, Port), Options) :-
		server_open_(_, Port, server_socket(Socket, _:Port), Options).

	server_accept_(server_socket(Socket, _), ClientSocket, ClientSocket, client(Host, Port), Options) :-
		{accept(Socket, Host/Port, ClientSocket)},
		(	member(type(binary), Options) ->
			set_stream_property(ClientSocket, encoding, octet)
		;	true
		).

	server_close_(server_socket(Socket, _)) :-
		close(Socket, Socket).

	current_host_(Host) :-
		get_flag(hostname, HostString),
		atom_string(Host, HostString).

	:- elif(current_logtalk_flag(prolog_dialect, gnu)).

	% GNU Prolog: socket/2, socket_connect/4, socket_bind/2, socket_listen/2, socket_accept/4

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Input, Output, Options) :-
		socket('AF_INET', Socket),
		socket_connect(Socket, 'AF_INET'(Host, Port), Input, Output),
		memberchk(type(Type), Options),
		set_stream_type(Input, Type),
		set_stream_type(Output, Type).

	server_open_(Host, Port, server_socket(Socket, Host:Port), Options) :-
		memberchk(backlog(N), Options),
		socket('AF_INET', Socket),
		socket_bind(Socket, 'AF_INET'(Host, Port)),
		socket_listen(Socket, N).

	server_open_(Port, server_socket(Socket, Port), Options) :-
		server_open_(_, Port, server_socket(Socket, _:Port), Options).

	server_accept_(server_socket(Socket, _), Input, Output, client(Client), Options) :-
		socket_accept(Socket, Client, Input, Output),
		memberchk(type(Type), Options),
		set_stream_type(Input, Type),
		set_stream_type(Output, Type).

	server_close_(server_socket(Socket, _)) :-
		socket_close(Socket).

	current_host_(Host) :-
		host_name(Host).

	:- elif(current_logtalk_flag(prolog_dialect, sicstus)).

	% SICStus Prolog: higher-level API with socket_client_open/3 and socket_server_open/[2,3]

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Stream, Stream, Options) :-
		memberchk(type(Type), Options),
		sockets:socket_client_open(inet(Host, Port), Stream, [type(Type)]).

	server_open_(Host, Port, server_socket(ServerSocket, Host:PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			),
			% SICStus may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_open_(Port, server_socket(ServerSocket, PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			),
			% SICStus may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_accept_(server_socket(ServerSocket, _), Stream, Stream, client(Client), Options) :-
		memberchk(type(Type), Options),
		sockets:socket_server_accept(ServerSocket, Client, Stream, [type(Type)]).

	server_close_(server_socket(ServerSocket, _)) :-
		sockets:socket_server_close(ServerSocket).

	current_host_(Host) :-
		sockets:current_host(Host).

	:- elif(current_logtalk_flag(prolog_dialect, shumway)).

	% Shumway Prolog: higher-level API with socket_client_open/3 and socket_server_open/[2,3]

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Stream, Stream, Options) :-
		memberchk(type(Type), Options),
		sockets:socket_client_open(inet(Host, Port), Stream, [type(Type)]).

	server_open_(Host, Port, server_socket(ServerSocket, Host:PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			),
			% SICStus may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_open_(Port, server_socket(ServerSocket, PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			),
			% SICStus may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_accept_(server_socket(ServerSocket, _), Stream, Stream, client(Client), Options) :-
		memberchk(type(Type), Options),
		sockets:socket_server_accept(ServerSocket, Client, Stream, [type(Type)]).

	server_close_(server_socket(ServerSocket, _)) :-
		sockets:socket_server_close(ServerSocket).

	current_host_(Host) :-
		sockets:current_host(Host).

	:- elif(current_logtalk_flag(prolog_dialect, swi)).

	% SWI-Prolog: tcp_connect/3, tcp_bind/2, tcp_listen/2, tcp_accept/3

	:- uses(list, [
		memberchk/2
	]).

	% workaround recent versions of SWI-Prolog defining tcp_connect/3
	% as a meta-predicate using an ambiguous template
	:- meta_predicate(socket:tcp_connect(*, *, *)).

	client_open_(Host, Port, Input, Output, Options) :-
		socket:tcp_connect(Host:Port, StreamPair, [domain(inet), nodelay(true)]),
		stream_pair(StreamPair, Input, Output),
		memberchk(type(Type), Options),
		set_stream(Input, type(Type)),
		set_stream(Output, type(Type)).

	server_open_(Host, Port, server_socket(Socket, Host:Port), Options) :-
		memberchk(backlog(N), Options),
		socket:tcp_socket(Socket),
		socket:tcp_setopt(Socket, reuseaddr),
		socket:tcp_bind(Socket, Host:Port),
		socket:tcp_listen(Socket, N).

	server_open_(Port, server_socket(Socket, Port), Options) :-
		memberchk(backlog(N), Options),
		socket:tcp_socket(Socket),
		socket:tcp_setopt(Socket, reuseaddr),
		socket:tcp_bind(Socket, Port),
		socket:tcp_listen(Socket, N).

	server_accept_(server_socket(Socket, _), Input, Output, client(Client), Options) :-
		socket:tcp_accept(Socket, ClientSocket, Peer),
		socket:tcp_open_socket(ClientSocket, StreamPair),
		stream_pair(StreamPair, Input, Output),
		memberchk(type(Type), Options),
		set_stream(Input, type(Type)),
		set_stream(Output, type(Type)),
		peer_to_host_port(Peer, Client).

	peer_to_host_port(Peer, Host) :-
		catch(socket:ip_name(Peer, Host), _, fail),
		!.
	peer_to_host_port(Peer, Host) :-
		catch(socket:tcp_host_to_address(Host, Peer), _, fail),
		!.
	peer_to_host_port(Host, Host) :-
		atom(Host),
		!.
	peer_to_host_port(_, unknown).

	server_close_(server_socket(Socket, _)) :-
		socket:tcp_close_socket(Socket).

	current_host_(Host) :-
		socket:gethostname(Host).

	:- elif(current_logtalk_flag(prolog_dialect, trealla)).

	% Trealla Prolog: higher-level API with socket_client_open/3 and socket_server_open/[2,3]

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Stream, Stream, Options) :-
		memberchk(type(Type), Options),
		sockets:socket_client_open(inet(Host, Port), Stream, [type(Type)]).

	server_open_(Host, Port, server_socket(ServerSocket, Host:PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Host:Port0, ServerSocket, [reuseaddr(true)])
			),
			% Trealla may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_open_(Port, server_socket(ServerSocket, PortInt), Options) :-
		memberchk(backlog(_N), Options),
		(	% Use internal variable for socket_server_open
			(	var(Port) ->
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			;	Port0 = Port,
				sockets:socket_server_open(Port0, ServerSocket, [reuseaddr(true)])
			),
			% Trealla may return the port as an atom, convert to integer
			(	atom(Port0) ->
				{atom_codes(Port0, Codes), number_codes(PortInt, Codes)}
			;	PortInt = Port0
			),
			% Unify Port with the integer value if it was a variable
			(	var(Port) ->
				Port = PortInt
			;	true
			)
		).

	server_accept_(server_socket(ServerSocket, _), Stream, Stream, client(Client), Options) :-
		memberchk(type(Type), Options),
		sockets:socket_server_accept(ServerSocket, Client, Stream, [type(Type)]).

	server_close_(server_socket(ServerSocket, _)) :-
		sockets:socket_server_close(ServerSocket).

	current_host_(Host) :-
		sockets:current_host(Host).

	:- elif(current_logtalk_flag(prolog_dialect, xvm)).

	% XVM: socket/2, socket_connect/4, socket_bind/2, socket_listen/2, socket_accept/4

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Input, Output, Options) :-
		socket('AF_INET', Socket),
		socket_connect(Socket, 'AF_INET'(Host, Port), Input, Output),
		memberchk(type(Type), Options),
		set_stream_type(Input, Type),
		set_stream_type(Output, Type).

	server_open_(Host, Port, server_socket(Socket, Host:Port), Options) :-
		memberchk(backlog(N), Options),
		socket('AF_INET', Socket),
		socket_bind(Socket, 'AF_INET'(Host, Port)),
		socket_listen(Socket, N).

	server_open_(Port, server_socket(Socket, Port), Options) :-
		server_open_(_, Port, server_socket(Socket, _:Port), Options).

	server_accept_(server_socket(Socket, _), Input, Output, client(Client), Options) :-
		socket_accept(Socket, Client, Input, Output),
		memberchk(type(Type), Options),
		set_stream_type(Input, Type),
		set_stream_type(Output, Type).

	server_close_(server_socket(Socket, _)) :-
		socket_close(Socket).

	current_host_(Host) :-
		host_name(Host).

	:- elif(current_logtalk_flag(prolog_dialect, ciao)).

	:- uses(list, [
		memberchk/2
	]).

	client_open_(Host, Port, Stream, Stream, Options) :-
		{sockets:connect_to_socket(Host, Port, Stream)},
		memberchk(type(Type), Options),
		{stream_basic:set_stream(Stream, type(Type))}.

	server_open_(Host, Port, server_socket(Socket, Host:Port), Options) :-
		memberchk(backlog(N), Options),
		{sockets:bind_socket(Port, N, Socket)}.

	server_open_(Port, server_socket(Socket, _:Port), Options) :-
		memberchk(backlog(N), Options),
		{sockets:bind_socket(Port, N, Socket)}.

	server_accept_(server_socket(Socket, _), Stream, Stream, client(_), Options) :-
		{sockets:socket_accept(Socket, Stream)},
		memberchk(type(Type), Options),
		{stream_basic:set_stream(Stream, type(Type))}.

	server_close_(server_socket(_, _)).

	current_host_(Host) :-
		{system:current_host(Host)}.

	:- endif.

:- end_object.
