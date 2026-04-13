#!/bin/sh
case $3 in
     -l) ( echo ft3d  p_l$\(MM\) 
         < $1 $2  -numero 3 | sort -u 
         echo p_genera ft3d ) | awk '{ for ( k=1 ; k<=NF ; k++) printf(" -l%s",$k)}' ;;
    lib) ( echo ft3d  p_l$\(MM\) 
         < $1 $2  -numero 3 | sort -u 
         echo p_genera ft3d ) | awk '{ for ( k=1 ; k<=NF ; k++) printf(" $(ml)/lib%s.a",$k)}' ;;
 -graph) ( echo p_l$\(MM\) 
         < $1 $2  -numero 3 | sort -u 
         ) | awk '{ for ( k=1 ; k<=NF ; k++) printf(" %s",$k)}' ;;

esac


