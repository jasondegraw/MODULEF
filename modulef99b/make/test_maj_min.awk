BEGIN {printf"MAJMIN='"}
{for (i=1;i<=NF;i++) printf("%s ",$i) ; printf"'"
}
