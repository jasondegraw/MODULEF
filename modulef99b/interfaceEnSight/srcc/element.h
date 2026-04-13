typedef struct {
  int type;
  int *nodes;
} t_item;
typedef struct {
  int type;
  int nb_nodes;
  int nb_edges;
  int nb_faces;
  t_item *subfaces;
  t_item *subedges;
} t_ELEMENT;
  
extern t_ELEMENT ELEMENT[];
