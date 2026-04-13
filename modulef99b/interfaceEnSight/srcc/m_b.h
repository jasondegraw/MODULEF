typedef struct{
  int longueur;
  int ntab;
  int lb0;
  int lb1;
  int lb2;
  int lb3;
  int lb4;
  int res[5];
} t_b_;

typedef struct{
  int  longueur;
  char titre[80];
  char date[8];
  char nomcre[24];
  char type_sd[4];
  int  niveau;
  int  etat;
  int  ntacm;
} t_b0;
typedef struct{
  char nom[4];
  int  adresse;
  int  nb_mots;
  int  var_type;
  char commentaire[72];
} t_b1des;
typedef struct{
  int longueur;
  int *indice;
  t_b1des  *desc;
  int    **itab;
  float  **rtab;
  double **dtab;
  char   **ctab;
} t_b1;
typedef struct{
  int longueur;
  int ntyp;
  int nind;
  int m1;
  int m2;
  int ncod;
  int nbloc;
  int noe;
  int nbbloc;
  int nd;
  int ntdl;
  int ncodsb;
} t_b2;
typedef struct{
  int longueur;
  int *indice;
} t_b3;
typedef struct{
  int    longueur;
  int    *itab;
  float  *rtab;
  char   *ctab;
  double *dtab;
} t_b4;
typedef struct{
  char nom[80];
  int  unit;
  t_b_ *t_;
  t_b0 *t0;
  t_b1 *t1;
  t_b2 *t2;
  t_b3 *t3;
  t_b4 *t4;
} t_b;

t_b *ReadB(char *fb);

t_b  *init_b ();
t_b_ *init_b_();
t_b0 *init_b0();
t_b1 *init_b1();
t_b2 *init_b2();
t_b3 *init_b3();
t_b4 *init_b4();

void stop_b (t_b  *b);
void stop_b_(t_b_ *b_);
void stop_b0(t_b0 *b0);
void stop_b1(t_b1 *b1);
void stop_b2(t_b2 *b2);
void stop_b3(t_b3 *b3);
void stop_b4(t_b4 *b4);

void open_b_(char *fichier, int *ll, int *unit);
void close_b_(int *unit);

void lire_b_ (int *unit, t_b_ *b_);
void lire_b0_(int *unit, t_b0 *b0);
void lire_b1_(int *unit, t_b1 *b1, int *ntacm);
void lire_b2_(int *unit, t_b2 *b2);
void lire_b3_(int *unit, t_b3 *b3);
void lire_b4_(int *unit, int *b4_longueur, int *b4_table);

