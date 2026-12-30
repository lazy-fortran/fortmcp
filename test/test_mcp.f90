program test_mcp
    use, intrinsic :: iso_fortran_env, only: int64, output_unit
    use fortstd_program
    use fortstd_status, only: status_t
    use fortstd_string, only: replace_all
    use fortstd_system, only: program_own, time_steady
    use fortstd_test, only: test_suite_t, test_suite_init, test_assert, &
        test_assert_equal_str, test_assert_equal_int, &
        test_suite_summary, test_suite_exit
    use fortstd_json_build, only: json_builder_t
    use fortmcp, only: MCP_FRAME_BARE_JSON, MCP_FRAME_CONTENT_LENGTH, &
        MCP_FRAME_UNKNOWN, mcp_server_t, mcp_server_init, mcp_read_message, &
        mcp_server_add_action, mcp_server_add_tool, mcp_answer, mcp_handle_tools_call, mcp_make_initialize_response, &
        mcp_make_tools_list_response, &
        mcp_make_tool_text_response, &
        mcp_make_tool_json_response, &
        mcp_extract_action, mcp_extract_id, mcp_extract_param
    implicit none

    type(test_suite_t) :: suite
    character(len=6) :: role

    call get_command_argument(1, role)
    if (role == 'listen') then
        call listen()
        stop
    end if
    call test_suite_init(suite, 'fortmcp')
    call test_mcp_initialize_response(suite)
    call test_mcp_tools_list_response(suite)
    call test_mcp_named_tools(suite)
    call test_mcp_answers(suite)
    call test_mcp_text_response(suite)
    call test_mcp_json_response(suite)
    call test_mcp_extract_action(suite)
    call test_mcp_extract_id(suite)
    call test_mcp_key_order(suite)
    call test_mcp_extract_param(suite)
    call test_mcp_framing_detect(suite)
    call test_reading(suite)
    call test_suite_summary(suite)
    call test_suite_exit(suite)

contains

    subroutine listen()
        !! The other end of `test_reading`: one line for each message.
        character(len=30) :: line
        integer :: framing, status
        integer(int64) :: before
        logical :: eof
        framing = MCP_FRAME_UNKNOWN
        do
            before = time_steady()
            call mcp_read_message(line, 20, framing, eof, status, timeout_ms=200)
            if (status == 1 .and. time_steady() - before < 200000000_int64) line = 'early'
            write (*, '(i0,1x,a)') status, trim(line)
            flush (output_unit)
            if (eof) exit
        end do
    end subroutine listen

    subroutine test_reading(suite)
        !! Messages in pieces, several at once, too long and cut off.
        type(test_suite_t), intent(inout) :: suite
        character(len=*), parameter :: LF = achar(10), CRLF = achar(13)//LF
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(status_t) :: st
        character(len=:), allocatable :: heard

        call program_own(job%program, st)
        call job%arguments%push('listen')
        job%input%kind = STREAM_PIPE
        job%output%kind = STREAM_PIPE
        call queue_open(queue, st)
        call program_start(run, job, st)
        call test_assert(suite, st%ok(), 'the reader starts')
        call queue_read(queue, run%output, 1, st)
        heard = ''
        call tell(queue, run, '{"a":', heard)
        call hear(queue, heard, '1 '//LF)
        call test_assert(suite, index(heard, '1 '//LF) == 1, 'half a message is none', heard)
        call tell(queue, run, '1}'//LF//'{"b":2}'//LF, heard)
        call hear(queue, heard, '2}'//LF)
        call test_assert(suite, index(heard, '0 {"a":1}'//LF//'0 {"b":2}'//LF) > 0, &
            'its rest and a further one', heard)
        call tell(queue, run, 'Content-Length: 7'//CRLF//CRLF//'{"c"'//LF, heard)
        call tell(queue, run, ':3{"d":4}'//LF, heard)
        call hear(queue, heard, '4}'//LF)
        call test_assert(suite, index(heard, '0 {"c"'//LF//':3'//LF) > 0, &
            'a message of a given length', heard)
        call tell(queue, run, '{'//repeat('x', 5000)//LF//'{"e":5}'//LF, heard)
        call hear(queue, heard, '5}'//LF)
        call test_assert(suite, index(heard, '-2 '//LF) > 0, 'one that is too long is left out', heard)
        call tell(queue, run, '{"f"', heard)
        call hear(queue, heard, 'never', 400000000_int64)
        call pipe_close(run%input, st)
        call hear(queue, heard, '-1 '//LF)
        call test_assert(suite, index(heard, '-2 '//LF//'-1 '//LF) > 0, &
            'the end inside a message, then the end', heard)
        call test_assert(suite, index(heard, 'early') == 0, 'no wait is too short', heard)
        call queue_close(queue, st)
        call program_close(run, st)
    end subroutine test_reading

    subroutine tell(queue, run, text, heard)
        !! A pipe takes the next text only once this one is written.
        type(queue_t), intent(inout) :: queue
        type(program_t), intent(in) :: run
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(inout) :: heard
        type(event_t) :: event
        type(status_t) :: st
        call queue_write(queue, run%input, text, 2, st)
        do while (st%ok())
            call queue_wait(queue, event, st, 20000000000_int64)
            if (event%kind == EVENT_DATA) heard = heard//replace_all(event%text, achar(13), '')
            if (event%kind == EVENT_WRITTEN .or. event%kind == EVENT_NONE) exit
        end do
    end subroutine tell

    subroutine hear(queue, heard, awaited, limit)
        !! Adds output until it contains `awaited`.
        type(queue_t), intent(inout) :: queue
        character(len=:), allocatable, intent(inout) :: heard
        character(len=*), intent(in) :: awaited
        integer(int64), intent(in), optional :: limit
        type(event_t) :: event
        type(status_t) :: st
        integer(int64) :: deadline
        deadline = time_steady() + 20000000000_int64
        if (present(limit)) deadline = time_steady() + limit
        do while (index(heard, awaited) == 0)
            call queue_wait(queue, event, st, deadline - time_steady())
            if (.not. st%ok() .or. event%kind == EVENT_NONE) return
            if (event%kind == EVENT_DATA) heard = heard//replace_all(event%text, achar(13), '')
        end do
    end subroutine hear

    subroutine test_mcp_initialize_response(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: response

        call mcp_make_initialize_response('7', '2025-03-26', 'demo', response)
        call test_assert(suite, index(response, '"jsonrpc":"2.0"') > 0, &
            'initialize response is jsonrpc response')
        call test_assert(suite, index(response, '"id":7,"result"') > 0, &
            'initialize response echoes id without padding')
        call test_assert(suite, &
            index(response, '"protocolVersion":"2025-03-26"') > 0, &
            'initialize response echoes protocol version')
        call test_assert(suite, index(response, '"name":"demo"') > 0, &
            'initialize response includes server name')
    end subroutine test_mcp_initialize_response

    subroutine test_mcp_tools_list_response(suite)
        type(test_suite_t), intent(inout) :: suite
        type(mcp_server_t) :: s
        character(len=:), allocatable :: response

        call mcp_server_init(s, 'demo', 'Fortran MCP server')
        call mcp_server_add_action(s, 'check', 'run project checks')
        call mcp_server_add_action(s, 'test', 'run tests')

        call mcp_make_tools_list_response('11', s, response)
        call test_assert(suite, index(response, '"name":"demo"') > 0, &
            'tools list includes tool name')
        call test_assert(suite, index(response, '"enum":["check","test"]') > 0, &
            'tools list includes actions')
        call test_assert(suite, index(response, '"required":["action"]') > 0, &
            'tools list requires action')
    end subroutine test_mcp_tools_list_response

    subroutine test_mcp_named_tools(suite)
        !! Tools with their own schemas are listed as such, and a call
        !! reaches the handler by the tool's name; a result with content
        !! goes out as the handler wrote it.
        type(test_suite_t), intent(inout) :: suite
        type(mcp_server_t) :: s
        character(len=:), allocatable :: response
        logical :: is_error

        call mcp_server_init(s, 'demo', 'Fortran MCP server')
        call mcp_server_add_tool(s, 'read', 'Read a file', &
            '{"type":"object","properties":{"file":{"type":"string"}},"required":["file"]}', &
            '{"readOnlyHint":true}')
        call mcp_server_add_tool(s, 'look', 'A picture', '{"type":"object"}')
        call mcp_make_tools_list_response('3', s, response)
        call test_assert(suite, index(response, '{"name":"read","description":"Read a file","inputSchema":' // &
            '{"type":"object","properties":{"file":{"type":"string"}},"required":["file"]},' // &
            '"annotations":{"readOnlyHint":true}}') > 0, 'a named tool listed with its schema and annotations')
        call test_assert(suite, index(response, '"action"') == 0, 'no action argument beside named tools')
        call mcp_handle_tools_call(s, '4', '{"jsonrpc":"2.0","id":4,"method":"tools/call","params":' // &
            '{"name":"read","arguments":{"file":"a.txt"}}}', named_handler, response, is_error)
        call test_assert(suite, index(response, '"text":"read a.txt"') > 0, 'a call reaches the tool by name')
        call mcp_handle_tools_call(s, '5', '{"jsonrpc":"2.0","id":5,"method":"tools/call","params":' // &
            '{"name":"look","arguments":{}}}', named_handler, response, is_error)
        call test_assert(suite, index(response, '"id":5,"result":{"content":[{"type":"image"') > 0, &
            'a result with content sent as written')
        call mcp_handle_tools_call(s, '6', '{"jsonrpc":"2.0","id":6,"method":"tools/call","params":' // &
            '{"name":"write","arguments":{}}}', named_handler, response, is_error)
        call test_assert(suite, index(response, 'unknown tool write') > 0, 'an unknown tool refused')
    end subroutine test_mcp_named_tools

    subroutine test_mcp_answers(suite)
        !! One message at a time, as a web server gets them.
        type(test_suite_t), intent(inout) :: suite
        type(mcp_server_t) :: s
        character(len=:), allocatable :: response
        logical :: is_last

        call mcp_server_init(s, 'demo', 'Fortran MCP server')
        call mcp_server_add_tool(s, 'read', 'Read a file', '{"type":"object"}')
        call mcp_answer(s, '{"id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}', &
            named_handler, response)
        call test_assert(suite, index(response, '"id":1,"result":{"protocolVersion":"2025-06-18"') > 0, 'initialize', response)
        call mcp_answer(s, '{"id":2,"method":"tools/call","params":{"name":"read","arguments":{"file":"a}\"b"}}}', &
            named_handler, response)
        call test_assert(suite, index(response, '"id":2,"result":{"content"') > 0, &
            'a brace and a quotation mark in a text are not of the message', response)
        call mcp_answer(s, '{"method":"notifications/initialized"}', named_handler, response, is_last)
        call test_assert(suite, response == '' .and. .not. is_last, 'no answer to a notification', response)
        call mcp_answer(s, '{"id":"x","method":"other"}', named_handler, response)
        call test_assert(suite, index(response, '"id":"x","error":{"code":-32601') > 0, 'an unknown method', response)
        call mcp_answer(s, '[1]', named_handler, response)
        call test_assert(suite, index(response, '"id":null,"error":{"code":-32700') > 0, 'no message', response)
        call mcp_answer(s, '{"id":3,"method":"shutdown"}', named_handler, response, is_last)
        call test_assert(suite, is_last .and. index(response, '"id":3,"result":null') > 0, 'the client is done', response)
    end subroutine test_mcp_answers

    subroutine named_handler(action, params, response, is_error)
        character(len=*), intent(in) :: action, params
        character(len=:), allocatable, intent(out) :: response
        logical, intent(out) :: is_error
        character(len=:), allocatable :: file
        is_error = .false.
        if (action == 'look') then
            response = '{"content":[{"type":"image","data":"AA==","mimeType":"image/png"}],"isError":false}'
            return
        end if
        call mcp_extract_param(params, 'arguments.file', file)
        response = action // ' ' // file
    end subroutine named_handler

    subroutine test_mcp_text_response(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: response

        call mcp_make_tool_text_response('13', 'line1"quoted"' // &
            char(10) // 'line2\backslash', .false., response)
        call test_assert(suite, index(response, '"text":"line1\"quoted\"') > 0, &
            'tool text response escapes quotes')
        call test_assert(suite, index(response, '"isError":false') > 0, &
            'tool text response sets isError false')
    end subroutine test_mcp_text_response

    subroutine test_mcp_json_response(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: response
        type(json_builder_t) :: jb

        jb%buf%buf = '{"ok":true,"status":"all"}'
        call mcp_make_tool_json_response('17', jb, .false., response)
        call test_assert(suite, index(response, '"ok":true') > 0, &
            'tool json response includes nested json')
        call test_assert(suite, index(response, '"isError":false') > 0, &
            'tool json response sets isError false')
    end subroutine test_mcp_json_response

    subroutine test_mcp_extract_action(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: action

        call mcp_extract_action('{"jsonrpc":"2.0","id":1,"method":"tools/call"}', &
            action)
        call test_assert_equal_str(suite, 'tools/call', action, &
            'extracts method field')

        call mcp_extract_action('{"jsonrpc":"2.0","method" : "initialized"}', action)
        call test_assert_equal_str(suite, 'initialized', action, &
            'extracts method with spacing')

        call mcp_extract_action('{"jsonrpc":"2.0","id":4}', action)
        call test_assert(suite, len_trim(action) == 0, &
            'missing method returns empty action')
    end subroutine test_mcp_extract_action

    subroutine test_mcp_key_order(suite)
        !! Members in any order: Claude Code sends the id last, after params.
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: id, method, version
        character(len=*), parameter :: line = '{"method":"initialize","params":{"protocolVersion":' // &
            '"2025-11-25","capabilities":{"roots":{"listChanged":true},"elicitation":{"form":{},"url":{}}},' // &
            '"clientInfo":{"name":"claude-code","version":"2.1.330"}},"jsonrpc":"2.0","id":0}'
        call mcp_extract_id(line, id)
        call mcp_extract_action(line, method)
        call mcp_extract_param(line, 'params.protocolVersion', version)
        call test_assert_equal_str(suite, id, '0', 'the id after params')
        call test_assert_equal_str(suite, method, 'initialize', 'the method before params')
        call test_assert_equal_str(suite, version, '2025-11-25', 'a member of params')
    end subroutine test_mcp_key_order

    subroutine test_mcp_extract_id(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: id

        call mcp_extract_id('{"jsonrpc":"2.0","id":9,"method":"initialized"}', id)
        call test_assert_equal_str(suite, '9', id, 'extracts numeric id')

        call mcp_extract_id('{"jsonrpc":"2.0","method":"initialized","id":"abc"}', id)
        call test_assert_equal_str(suite, 'abc', id, 'extracts quoted id')

        call mcp_extract_id('{"jsonrpc":"2.0","method":"initialized"}', id)
        call test_assert(suite, len_trim(id) == 0, 'missing id returns empty string')
    end subroutine test_mcp_extract_id

    subroutine test_mcp_extract_param(suite)
        type(test_suite_t), intent(inout) :: suite
        character(len=:), allocatable :: value

        call mcp_extract_param('{"jsonrpc":"2.0",'// &
            '"params":{"action":"build","dir":"/tmp"},'// &
            '"method":"tools/call"}', &
            'params.action', value)
        call test_assert_equal_str(suite, 'build', value, &
            'extracts nested params action')

        call mcp_extract_param('{"params":{"arguments":{"action":"test","dir":"/tmp"}}', &
            'params.arguments.action', value)
        call test_assert_equal_str(suite, 'test', value, &
            'extracts nested params.arguments.action')

        call mcp_extract_param('{"params":{"mode":3}', 'params.mode', value)
        call test_assert_equal_str(suite, '3', value, &
            'extracts numeric nested value')

        call mcp_extract_param('{"params":{"mode":3}', 'params.action', value)
        call test_assert(suite, len_trim(value) == 0, &
            'returns empty for missing nested key')
    end subroutine test_mcp_extract_param

    subroutine test_mcp_framing_detect(suite)
        type(test_suite_t), intent(inout) :: suite
        type(mcp_server_t) :: s
        character(len=:), allocatable :: response
        integer :: i

        call mcp_server_init(s, 'demo', 'Fortran MCP server')
        call test_assert_equal_int(suite, MCP_FRAME_BARE_JSON, s%framing_mode, &
            'server initializes with bare-json framing')

        do i = 1, 40
            call mcp_server_add_action(s, 'a'//trim(adjustl(to_string(i))), &
                'x')
        end do
        call test_assert(suite, .true., &
            'adding many actions does not terminate immediately')

        call mcp_make_tools_list_response('999', s, response)
        call test_assert(suite, len_trim(response) > 0, &
            'tools/list response is produced after many actions')

        call test_assert(suite, s%framing_mode == MCP_FRAME_BARE_JSON .or. &
            s%framing_mode == MCP_FRAME_CONTENT_LENGTH .or. &
            s%framing_mode == MCP_FRAME_UNKNOWN, &
            'framing mode is one of expected values')
    end subroutine test_mcp_framing_detect

    function to_string(i) result(out)
        integer, intent(in) :: i
        character(len=16) :: out
        write(out, '(i0)') i
    end function to_string

end program test_mcp
