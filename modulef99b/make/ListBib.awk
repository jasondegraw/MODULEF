BEGIN { i = 0;option=0;nOrdre = 0;nS=1}
/list:/ { for ( k=2 ; k<=NF ; k++ ) s[nS++]=$k ;}
("bibliotheques" == $1) || ("libraries" == $1)  { i++;option=2;nlist=0}
/tri des bibliotheques/ {if (nOrdre) option = 0 
                         else option = 11}
/sorting of libraries/ {if (nOrdre) option = 0 
                         else option = 11}
(NF == 0) && (option ==11) { option = 10 }
(NF > 0) &&  (option == 10) { for (k=1;k<= NF;k++) o[nOrdre++] = $k };

(NF == 0) &&  (option == 1)  { 
         option = 0 ; printf("%s",s[i]) ; qqq =0; f3d = 1
         for (ko=0 ; ko < nOrdre ; ko++ ) 
            {for (k=0 ; k < nlist ; k++ ) 
               if (o[ko] == list[k] ) 
                 if (list[k] ~ /zzzz*/)  printf(" $(ZZZZ)")
                 else if (list[k] ~ /blas*/) printf(" $(BLAS)")
                 else if (list[k] ~ /p_.*/) 
                   {if (f3d) printf(" $(F3D)");
                    f3d = 0;}
                 else if (list[k] == "ppal") qqq++
                 else if (list[k] ~ /ft3d/)  
                   {if (f3d) printf(" $(F3D)");
                    f3d = 0;}
                 else if (list[k] ~ /u_.*/) printf(" $(UTIL)")
                 else  printf(" %s",list[k]) ;};
            printf ("\n");}  
(NF == 0) &&  (option == 2)  { option = 1 } 
( NF > 0 ) &&  (option==1) { for ( k=1 ; k<=NF; k++ ) list[nlist++] = $k;}

