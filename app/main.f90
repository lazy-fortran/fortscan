program fortscan
    !! Multi-page document scanning and PDF assembly.
    use scan_cli, only: arg_list_t, common_opts_t, cli_args, init_opts, usage, pack_cmd, report
    use scan_commands, only: scan_cmd, caps_cmd, discover_cmd
    use scan_splice, only: splice_cmd
    use scan_gui_cmd, only: gui_cmd
    implicit none
    type(arg_list_t) :: args
    type(common_opts_t) :: o
    integer :: code
    args = cli_args()
    call init_opts(o)
    if (args%n == 0) then
        call usage()
        stop 2, quiet=.true.
    end if
    select case (args%a(1)%s)
    case ('pack')
        code = pack_cmd(args, o)
    case ('scan')
        code = scan_cmd(args, o)
    case ('caps')
        code = caps_cmd(args, o)
    case ('discover')
        code = discover_cmd(args, o)
    case ('splice')
        code = splice_cmd(args, o)
    case ('gui')
        code = gui_cmd(args, o)
    case ('-h', '--help', 'help')
        call usage()
        code = 0
    case default
        call report(args%a(1)%s, 'unknown command')
        call usage()
        code = 2
    end select
    if (code /= 0) stop code, quiet=.true.
end program fortscan
