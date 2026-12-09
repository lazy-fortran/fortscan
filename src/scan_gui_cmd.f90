module scan_gui_cmd
    !! The gui command: opens the scanning window with optional images.
    use fortui, only: ui_run, ui_shutdown
    use fortui_backends, only: ui_init
    use scan_cli, only: arg_list_t, common_opts_t, report, temp_dir
    use scan_gui, only: gui_setup, gui_frame, gui_import
    implicit none
    private
    public :: gui_cmd

contains

    integer function gui_cmd(args, o) result(code)
        type(arg_list_t), intent(in) :: args
        type(common_opts_t), intent(inout) :: o
        integer :: stat, k
        code = 1
        call gui_setup(temp_dir())
        call ui_init('gui', 1400, 900, 'fortscan', stat=stat)
        if (stat /= 0) then
            call report('gui', 'no graphical display')
            return
        end if
        do k = 2, args%n
            call gui_import(args%a(k)%s)
        end do
        if (o%verbose) print '(a)', 'window closed'
        call ui_run(gui_frame)
        call ui_shutdown()
        code = 0
    end function gui_cmd
end module scan_gui_cmd
