typedef struct{
  char filename[81];
  char name[81];
  char descrip[81];
  int  ndl;
  int  num;
  float *data;
} t_variable;

typedef struct{
  char name[81];
  char descrip[81];
  char geom_nom[81];
  int  geom_change;
  int  nb_temps;
  int  nb_var;
  float *temps;
  t_variable *variable;
} t_variables;


t_variables *init_variables();
Result *init_result();
int WriteVariables(t_variables *resultat);
int write_results(char *nfres, t_variables *resultat);
