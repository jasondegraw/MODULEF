/* CONTRIBUTION DE THOMSON-CSF DU LCR 
/*     TEL  60 19 70 00
/*     M. PHILIPPE MICHEL
*/
/* #include <gks/ansicgks.h> */
#include "underscore.h"

#define MIN(x,y) ((x)<(y) ? (x) : (y))
#define MAX(x,y) ((x)>(y) ? (x) : (y))

#define WTYPE "sun_tool"

#define     MAXX 500

#define XPOS 200
#define YPOS 0
#define NB_COULEURS 128
#define COEF (40.0/30.0)
#define LARGEUR 700
#define HAUTEUR 525          /* LARGEUR*0.75 */
#define LABEL "Modulef"

#define DOT 1
#define PLUS 2
#define ASTERISK 3
#define CIRCLE 4

#define SEGMENT_INITIAL 1

void            my_resize_proc(wkid)
Gws             *wkid;
{
    int                 i, perrind;
    Gdspsize            cdspsz, ginqcurdisplaysize();
    Gnlimit             wswindow;
    Gdlimit             wsviewport;
    float               pixratio;

    cdspsz = ginqcurdisplaysize(*wkid, &perrind, &pixratio);
    wswindow.xmin = 0.0;
    wswindow.ymin = 0.0;
    wswindow.xmax = 1.0;
    wswindow.ymax = 0.75;
    wsviewport.xmin = 0.0;
    wsviewport.ymin = 0.0;
    wsviewport.xmax = cdspsz.device.x;
    wsviewport.ymax = cdspsz.device.y;
    gsetwsviewport(*wkid, &wsviewport);
    gsetwswindow(*wkid, &wswindow);
}

call(perifsc)(icodop, v1, v2, v3, i1, i2, i3, ich, string)
float      *v1, *v2, *v3;
long int *icodop, *i1, *i2, *i3, *ich;
char       *string;

{
    static Gwpoint vt[10], polygone[MAXX], charup;
    static Gcobundl rvb[NB_COULEURS];
    static int errfil=7, transform, errind;
    static int type, color;
    static float epais, height;
    static int fac;
    static Gws ws=1;
    static Gchar *conid = NULL, *wstype = WTYPE;
    static Gcofac couleurs;
    static Gwlimit window;
    static Gnlimit viewport;
    static Gtxfp txfp;
    static int i, k, inf, sup, index;
    static float r, v, b, xx, yy, dd;
    static Gks_ws_config config;

    switch(*icodop) {
    case 1:               /* Initialisation du terminal */
     {
         fprintf(stderr, "Initialisation perifs. sun\n");
         fflush(stderr);

         config = gks_ws_config_get_installed(WTYPE);
         gks_ws_config_set(config,
                     GKS_TOOL_X, XPOS,
                     GKS_TOOL_Y, YPOS,
                     GKS_TOOL_WIDTH, LARGEUR,
                     GKS_TOOL_HEIGHT, HAUTEUR,
                     GKS_NUM_COLOUR, NB_COULEURS,
                     GKS_TOOL_LABEL, LABEL,
                     GKS_PANEL, GKS_NONE,
                     GKS_TEXTSW ,GKS_NONE,
                     GKS_DC_SIZING, GKS_DYNAMIC,
                     GKS_RESIZE_PROC, my_resize_proc,
                     0);
         gks_ws_config_install(config);
         gks_ws_config_destroy(config);
         
         gopengks(stderr, GMEMORY);
         gopenws(ws, conid, wstype);
         gactivatews(ws);
         gsetdeferral(ws, BNIG, SUPPRESSED);

         height = 0.25;     /* hauteur des caracteres */
         epais = 1.0;

                    /* Transformation */
         transform = 1;
         window.xmin = 0.0;
         window.xmax = 40.0;
         window.ymin = 0.0;
         window.ymax = 30.0;
         gsetwindow(transform, &window);
         viewport.xmin = 0.0;
         viewport.xmax = 1.0;
         viewport.ymin = 0.0;
         viewport.ymax = 0.75;
         gsetviewport(transform, &viewport);
         my_resize_proc(&ws);
         gselnormtran(transform);
         gsetclip(CLIP);
         gsetfillintstyle(SOLID);

                    /* Texte et caracteres */
         txfp.font = GFONT_ROMAN_SIMPLEX;
         txfp.prec = STRING;
         gsettextfontprec(&txfp);
         
         gsetcharheight(height);
         gsetcharexp(1.0);
         gsetcharspace(0.25);
         charup.x = 0.0;
         charup.y = 1.0;
         gsetcharup(&charup);

                    /* Lignes */
         gsetlinetype(SOLID);
         gsetlinewidth(epais);

                    /* Couleurs */
         couleurs = ginqcolourfac(wstype, &errind);
         for (i=0; i<couleurs.colours; i++)
          rvb[i] = ginqcolourrep(wstype, i, REALIZED, &errind);
         r = 1.0-rvb[0].red;
         v = 1.0-rvb[0].green;
         b = 1.0-rvb[0].blue;
         dd = 1.0E+30;
         for (i=1; i<couleurs.colours; i++) {
          if ((r-rvb[1].red)*(r-rvb[1].red)
              +(v-rvb[1].green)*(v-rvb[1].green)
              +(b-rvb[1].blue)*(b-rvb[1].blue) < dd) {
              color = i;
              dd = ((r-rvb[1].red)*(r-rvb[1].red)
                 +(v-rvb[1].green)*(v-rvb[1].green)
                 +(b-rvb[1].blue)*(b-rvb[1].blue));
          }
         }
         fac = 0;
         gsettextcolour(color);
         gsetmarkercolour(color);
         gsetfillcolour(color);
         gsetlinecolour(color);
         gcreateseg(SEGMENT_INITIAL);
     }; break;

    case 2:                 /* Definition des caracteristiques graphiques */
     {
         if (*i3 >= 0) {
          color = *i3%couleurs.colours;
          gsettextcolour(color);
          gsetmarkercolour(color);
          gsetfillcolour(color);
          gsetlinecolour(color);
         }
     }; break;

    case 3:               /* Definition des traits */
     {
         if (*i1 >= 0) {
          type = *i1%4;
          gsetlinetype(type+1);
         }
         if (*v1 >= 0.0) {
          epais = (floor(*v1*COEF/40.0)>1.0 ? floor(*v1*COEF/40.0):1.0);
          gsetlinewidth(epais);
         }
     }; break;

    case 4:               /* Trace d'un segment de droite */
     {
         if (type >=0) {
          if (!fac) {
              vt[0].x = v1[0];
              vt[0].y = v1[1];
              vt[1].x = v2[0];
              vt[1].y = v2[1];
              gpolyline(2, vt);
          } else {     /* Facette a remplir */
              if (index == 0) {
               polygone[index].x = v1[0];
               polygone[index++].y = v1[1];
              }
              polygone[index].x = v2[0];
              polygone[index++].y = v2[1];
          }
         }
     }; break;

    case 5:               /* Trace d'un texte */
     {
         if (type >=0) {
          vt[0].x = v1[0];
          vt[0].y = v1[1];
          if (*i1 == 1) {
              switch(*string) {
              case '.': gsetmarkertype(DOT); break;
              case '+': gsetmarkertype(PLUS); break;
              case '*': gsetmarkertype(ASTERISK); break;
              case 'O': gsetmarkertype(CIRCLE); break;
              }
              gpolymarker(1, vt);
          }
          gtext(vt, string);
         }
     }; break;

    case 6:               /* Debut d'une zone designable */
     {}; break;
     
    case 7:               /* Fin d'une zone designable */
     {}; break;

    case 8:               /* Caracteristiques du trace des textes */
     {
         if (*v1 >= 0) {
          gsetcharexp(1.0);
          gsetcharheight(1.25*(*v1));
          charup.x = sin(*v2);
          charup.y = cos(*v2);
          gsetcharup(&charup);
         }
     }; break;

    case 9:               /* Debut d'une facette */
     {
         fac = 1;
         index = 0;
     }; break;

    case 10:               /* Fin d'une facette */
     {
         fac = 0;
         if (index >= 2)
          gfillarea(index,polygone);
     }; break;

    case 11:               /* Effacement de l'ecran */
     {
         gcloseseg();
         gclearws(ws, CONDITIONALLY);
         gcreateseg(SEGMENT_INITIAL);
     }; break;

    case 12:               /* Affichage d'un segment */
     {}; break;

    case 13:               /* Ouverture d'un segment */
     {}; break;
     
    case 14:               /* Fermeture d'un segment */
     {}; break;

    case 15:               /* Destruction d'un segment */
     {}; break;

    case 16:               /* Effacement d'un segment */
     {}; break;

    case 17:               /* Demande de la taille de l'ecran */
     {
         v1[0] = 0.0;
         v1[1] = 40.0;
         v1[2] = 0.0;
         v1[3] = 30.0;
     }; break;

    case 18:               /* Test d'existence d'un segment */
     {}; break;

    case 19:               /* Liste des segments existants */
     {}; break;

    case 20:               /* Mise a jour de l'ecran */
     {
         gredrawsegws(ws);
     }; break;

    case 21:               /* Fin, fermeture du peripherique */
     {
         gcloseseg();
         gdeactivatews(ws);
         gclosews(ws);
         gclosegks();
     }; break;

    case 22:               /* Passage en mode stereo */
     {}; break;

    case 23:               /* Couleur courante */
     {
         v1[0] = rvb[color].red;
         v2[0] = rvb[color].green;
         v3[0] = rvb[color].blue;
     }; break;

    case 24:               /* Mettre la couleur courante */
     {
         rvb[color].red = *v1;
         rvb[color].green = *v2;
         rvb[color].blue = *v3;
         gsetcolourrep(ws, color, &rvb[color]);
     }; break;

    case 25:               /* Nombre de couleurs */
     {
         *i1 = couleurs.colours;
     }; break;

    case 26:               /* Definir une table de couleurs */
     {
         inf = MAX(MIN(*i1, *i2), 0);
         sup = MIN(MAX(*i1, *i2), couleurs.colours-1);
         for(i=inf,k=0; i<=sup; i++,k++) {
          rvb[i].red = MIN(MAX(v1[k], 0.0), 1.0);
          rvb[i].green = MIN(MAX(v2[k], 0.0), 1.0);
          rvb[i].blue = MIN(MAX(v3[k], 0.0), 1.0);
          gsetcolourrep(ws, i, &rvb[i]);
         }               /* On force les 2 premieres a noir et blanc */
         rvb[0].red = 1.0;
         rvb[0].green = 1.0;
         rvb[0].blue = 1.0;
         gsetcolourrep(ws, 0, &rvb[0]);
         rvb[1].red = 0.0;
         rvb[1].green = 0.0;
         rvb[1].blue = 0.0;
         gsetcolourrep(ws, 1, &rvb[1]);
         *i3 = 0;          /* table modifiable */
     }; break;

    case 27:               /* Nombre de couleurs et table */
     {
         inf = MAX(MIN(*i1, *i2), 0);
         sup = MIN(MAX(*i1, *i2), couleurs.colours-1);
         for(i=inf,k=0; i<=sup; i++,k++) {
          v1[k] = rvb[i].red;
          v2[k] = rvb[i].green;
          v3[k] = rvb[i].blue;
         }
     }; break;
     
    case 28:               /* Clip hard pour les textes */
     {}; break;
     
    case 29:               /* Effacement selectif */
     {
         *i1 =0;
     }; break;

    case 30:               /* Existence d'entrees */
     {
         *i1 = 0;
     }; break;

    case 31:               /* Qualite maximale des textes */
     {
         *i1 = 1;
     }; break;

    case 32:               /* Centrage du texte */
     {}; break;

    case 33:               /* Nombre maximum de segments geres */
     {
         *i1 = 0;
     }; break;
     
    case 34:               /* Numero de la couleur courante */
     {
         *i1 = color;
     }; break;

    case 35:               /* Hard-Copy  */
      {  
          printf("Pas de Hard-Copy d\'implemente pour ce terminal");
      };break;
         
    case 36:  /* commentaire  */
      {  
          printf("Pas de commentaire d\'implemente pour ce terminal");
      };break;

    default:
     {
         if (*icodop < 0) {
          if (*icodop == -1) {
              fprintf(stderr,
                   "     %i GKS SUN    (entrees possibles)\n",*i1);
          }
          else if (*icodop == -2) {}
          else if (*icodop == -3) {}
          else {
              fprintf(stderr,
                   "Erreur perifs Sun. CODOP inconnu : %i", *icodop);
          }
          fflush(stderr);
         }
     }
    }
}
