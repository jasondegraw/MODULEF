typedef struct s_element{  
  int ref;
  int type;
  int *noeuds;
  struct s_element *prox;
  struct s_element *prox2;
} t_element;

typedef struct{
  int nb_elems;
  int nb_faces;
  int nb_edges;
  t_element *elem0;
  t_element *face0;
  t_element *edge0;
} t_domain;

Geometry *GeomDomain(char *descrip1,
		     char *descrip2,
		     int nodeID,
		     int elemID,
		     Coords *coords,
		     t_domain *Domain,
		     int sdParts,
		     int refParts,
		     int npmax);
