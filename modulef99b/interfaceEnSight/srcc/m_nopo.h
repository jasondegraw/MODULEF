typedef struct {
  int  longueur;
  int  ntab;
  int  lnop0;
  int  lnop1;
  int  lnop2;
  int  lnop3;
  int  lnop4;
  int  lnop5;
  int  res[6];
} t_nop;

typedef struct {
  int  longueur;
  char titre[80];
  char date[8];
  char nomcre[24];
  char type_sd[4];
  int  niveau;
  int  etat;
  int  ntacm;
} t_nop0;

typedef struct {
  char nom[4];
  int  adresse;
  int  nb_mots;
  int  var_type;
  char commentaire[72];
} t_nop1des;
     
typedef struct {
  int  longueur;
  int *indice;
  t_nop1des *desc;
  int    **itab;
  float  **rtab;
  double **dtab;
  char   **ctab;
} t_nop1;

typedef struct {
  int  longueur;
  int  ndim;
  int  ndsr;
  int  ndsd;
  int  ncopnp;
  int  ne;
  int  nepo;
  int  nseg;
  int  ntri;
  int  nqua;
  int  ntet;
  int  npen;
  int  nhex;
  int  nsup;
  int  nef;
  int  noe;
  int  n1;
  int  iset;
  int  iseq;
  int  isete;
  int  isepe;
  int  isehe;
  int  np;
  int  ntycoo;
  int  lpgdn;
  int  nbegm;
  int  lnop5;
  int  ntacoo;
} t_nop2;

typedef struct {
  int  longueur;
} t_nop3;

typedef struct {
  int  longueur;
  float *coor;
} t_nop4;

typedef struct {
  int  longueur;
  int *table;
} t_nop5;

typedef struct {
  char nom[80];
  int  unit;
  t_nop  *t;
  t_nop0 *t0;
  t_nop1 *t1;
  t_nop2 *t2;
  t_nop3 *t3;
  t_nop4 *t4;
  t_nop5 *t5;
} t_nopo;

t_nopo *ReadNopo(char *fnopo);

t_nopo *init_nopo();
t_nop  *init_nop();
t_nop0 *init_nop0();
t_nop1 *init_nop1();
t_nop2 *init_nop2();
t_nop3 *init_nop3();
t_nop4 *init_nop4();
t_nop5 *init_nop5();

void stop_nopo(t_nopo *nopo);

void stop_nop (t_nop  *nop) ;
void stop_nop0(t_nop0 *nop0);
void stop_nop1(t_nop1 *nop1);
void stop_nop2(t_nop2 *nop2);
void stop_nop3(t_nop3 *nop3);
void stop_nop4(t_nop4 *nop4);
void stop_nop5(t_nop5 *nop5);

void open_nopo_(char *fichier, int *ll, int *unit);
void close_nopo_(int *unit);

void lire_nop_ (int *unit, t_nop  *nop );
void lire_nop0_(int *unit, t_nop0 *nop0);
void lire_nop1_(int *unit, t_nop1 *nop1, int *ntacm);
void lire_nop2_(int *unit, t_nop2 *nop2);
void lire_nop3_(int *unit, t_nop3 *nop3);
void lire_nop4_(int *unit, int *nop4_longueur, int *nop4_table);
void lire_nop5_(int *unit, int *nop5_longueur, int *nop5_table);
