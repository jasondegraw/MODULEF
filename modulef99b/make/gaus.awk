{
if ($1 == "gausxx") 
   { 
     printf("%s ",$1) 
     for (k=2 ; k <= NF ; k++ ) 
       {
         if ($k == "utsd") printf"resb utsd " 
         else printf("%s ",$k) 
       }
    printf("\n")
    }
else if ($1 == "emc2_gro") 
   { 
     printf("emc2_gros ") 
     for (k=2 ; k <= NF ; k++ ) printf("%s ",$k) 
     printf("\n")
    }
else if ($1 == "emc2_pet") 
   { 
     printf("emc2_petit ") 
     for (k=2 ; k <= NF ; k++ ) printf("%s ",$k) 
     printf("\n")
    }
else if ($1 == "edit_but") 
   { 
     printf("%s ",$1) 
     for (k=2 ; k <= NF ; k++ ) 
       {
         if ($k == "calc") printf"calc emc2 " 
         else printf("%s ",$k) 
       }
    printf("\n")
    }
else print $0

}
