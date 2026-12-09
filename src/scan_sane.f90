module scan_sane
    !! USB and other SANE-only scanners through the external `scanimage`
    !! command: one platen page, or every page of a feeder with --batch.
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
        error = ''
        allocate(character(len=512) :: files(0))
        write(res, '(i0)') resolution
        batch = index(source, 'ADF') > 0 .or. index(source, 'Feeder') > 0 .or. &
            index(source, 'Duplex') > 0
        call execute_command_line('rm -f "' // workdir // '"/sane-*.png')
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
