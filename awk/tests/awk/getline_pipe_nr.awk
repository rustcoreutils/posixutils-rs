BEGIN {
    # POSIX 85922-85953: neither `cmd | getline` nor `getline < file`
    # modifies NR or FNR (matching gawk and mawk).
    "echo a" | getline x
    print x, NR, FNR
    "echo b" | getline y
    print y, NR, FNR
}
