BEGIN { val="" }

{
if (val == $1) printf(" %s",$3)
else printf("\n %s %s %s",$1,$2,$3) ;
val = $1
}

END { printf("\n" ) }
