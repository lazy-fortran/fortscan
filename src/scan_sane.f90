module scan_sane
    !! USB and other SANE-only scanners through the external `scanimage`
    !! command: one platen page, or every page of a feeder with --batch.
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, ends_with, starts_with
    use fortstd_system, only: file_remove, folder_list
    implicit none
    private
    public :: sane_scan

contains

    subroutine sane_scan(device, source, resolution, gray, workdir, files, error)
        !! Scans into PNG files in workdir and lists them in page order.
        !! source is "" for the device default, else a SANE source name
        !! such as "Flatbed" or "ADF Duplex".
        character(*), intent(in) :: device, source, workdir
        integer, intent(in) :: resolution
        logical, intent(in) :: gray
        character(len=:), allocatable, intent(out) :: files(:)
        character(:), allocatable, intent(out) :: error
        character(:), allocatable :: cmd
        character(len=16) :: res
        character(len=512) :: name
        integer :: code, k, u, ios
        logical :: batch, there
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        error = ''
        allocate(character(len=512) :: files(0))
        write(res, '(i0)') resolution
        batch = index(source, 'ADF') > 0 .or. index(source, 'Feeder') > 0 .or. &
            index(source, 'Duplex') > 0
        call folder_list(workdir, names, kinds, status)
        do k = 1, names%n
            if (.not. starts_with(names%items(k)%s, 'sane-') .or. &
                .not. ends_with(names%items(k)%s, '.png')) cycle
            call file_remove(workdir // '/' // names%items(k)%s, status)
        end do
        cmd = 'scanimage --format=png --resolution ' // trim(res) // ' --mode ' // &
            trim(merge('Gray ', 'Color', gray))
        if (len(device) > 0) cmd = cmd // ' -d "' // device // '"'
        if (len(source) > 0) cmd = cmd // ' --source "' // source // '"'
        if (batch) then
            cmd = cmd // ' --batch="' // workdir // '/sane-%04d.png"'
        else
            cmd = cmd // ' -o "' // workdir // '/sane-0001.png"'
        end if
        call execute_command_line(cmd // ' 2> "' // workdir // '/sane.log"', exitstat=code)
        ! A feeder batch ends with an error status once the feeder is empty.
        do k = 1, 9999
            write(name, '(a, i4.4, a)') workdir // '/sane-', k, '.png'
            inquire(file=trim(name), exist=there)
            if (.not. there) exit
            files = [character(len=512) :: files, name]
        end do
        if (size(files) == 0) then
            error = 'scanimage produced no page'
            open(newunit=u, file=workdir // '/sane.log', status='old', iostat=ios)
            if (ios == 0) then
                read(u, '(a)', iostat=ios) name
                if (ios == 0) error = error // ': ' // trim(name)
                close(u)
            end if
        else if (code /= 0 .and. .not. batch) then
            error = 'scanimage failed'
        end if
    end subroutine sane_scan
end module scan_sane
