#define MAXDESCRIP 80
typedef struct {
  char name[16];
  char descrip[MAXDESCRIP];
  int num;
  int *id;
} t_ddl;

t_ddl *ReadDdl(char *nfddl, int *nb_var);
t_ddl *init_ddl();
void stop_ddl(t_ddl *ddl);
