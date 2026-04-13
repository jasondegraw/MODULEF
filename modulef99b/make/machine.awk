BEGIN {
  printf(" Entrez le type de la machine sur laquelle vous effectuez ");
  printf("cette installation\n");
  printf(" Pour les types de machine suivants :\n");
      }
{ 
   if ($1=="alpha"||$1=="apollo"||$1=="cray"||$1=="cvx"||\
       $1=="hp700"||$1=="linux"||$1=="rs6000"||$1=="silico"||\
       $1=="sun"||$1=="solaris"||\
       $1=="vax"||$1=="ultrix") 
         printf("%s, ",$1) 
}
   
END {
  printf("\n le repertoire contenant les utilitaires non portables ");
  printf("sera specifique \n a la machine.\n");
  printf(" Nom de votre machine : ")}

