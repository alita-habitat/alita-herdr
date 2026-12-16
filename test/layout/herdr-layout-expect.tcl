# Allocate a controlling PTY for an interactive Emacs and preserve its output.

set timeout 20
set command [lindex $argv 0]
set command_arguments [lrange $argv 1 end]
set env(TERM) xterm-256color

spawn {*}[linsert $command_arguments 0 $command]
expect {
    timeout {
        exit 2
    }
    eof {
    }
}

set status [wait]
# A signalled process can have zero in the exit-code slot.
if {[llength $status] != 4 || [lindex $status 2] != 0} {
    puts stderr "Emacs did not exit normally: $status"
    exit 1
}
exit [lindex $status 3]
