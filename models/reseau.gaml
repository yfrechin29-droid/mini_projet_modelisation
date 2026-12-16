/**
* Name: reseau
* Description: Secours en ville sur un réseau routier OpenStreetMap.
*   Des accidents apparaissent au hasard. Une ambulance (SAMU) part d'un hôpital, va sur le lieu
*   de l'accident, prend le patient en charge et l'emmène à l'hôpital le plus rapide à rejoindre.
*   Les pompiers partent de la caserne, vont sur l'accident, emmènent la victime à l'hôpital puis
*   rentrent à la caserne. Véhicule vide = rouge, véhicule avec un patient = bleu.
*
*   Bus (arrêts et voies de bus OSM), vélos et piétons circulent aussi ; les voitures cèdent le passage
*   aux piétons sur les passages piétons OSM. Sirène sonore quand les pompiers partent en intervention.
*   Scénario « Tempête » : toutes les vitesses baissent, il y a plus d'accidents et des arbres bloquent des routes.
*   Agents : route, intersection, feu, passage_pieton, batiment, hopital, caserne, arret_bus, accident,
*            voiture, bus, velo, pieton, vehicule_secours.
*   Interactions locales :
*     - chaque route calcule sa vitesse à partir des véhicules qui roulent dessus ;
*     - les feux tricolores (réels, issus d'OSM) arrêtent les voitures ; les secours passent au rouge en ralentissant ;
*     - une voiture qui entend une sirène à moins de 80 m se range sur le côté,
*       sauf quelques conducteurs distraits ("mamies") qui ralentissent le véhicule de secours ;
*     - les secours recalculent leur itinéraire avec le trafic toutes les 30 s (contournent bouchons et travaux).
*   Données OSM utilisées : highway (type de route), maxspeed, lanes, oneway, junction,
*     highway=construction (routes en travaux, fermées), access / motor_vehicle = no ou private
*     (interdites aux voitures, ouvertes aux secours), amenity=hospital, amenity=fire_station
*     (ou building=fire_station) et highway=traffic_signals / crossing=traffic_signals (feux).
* Tags: osm, gis, traffic, emergency, hospital, fire, traffic lights
*/

model reseau

global {

	// =====================================================================
	// 1. DONNÉES OSM
	// =====================================================================
	string fichier_osm <- "../includes/map.osm";

	map filtrage <- map([
		"highway"::["motorway", "motorway_link", "trunk", "trunk_link", "primary", "primary_link",
		            "secondary", "secondary_link", "tertiary", "tertiary_link",
		            "unclassified", "residential", "living_street", "construction", "traffic_signals",
		            "busway", "bus_stop", "crossing", "footway", "pedestrian", "path", "cycleway"],
		"crossing"::["traffic_signals"],
		"building"::["yes", "house", "residential", "apartments", "detached", "semidetached_house", "terrace",
		             "commercial", "retail", "office", "industrial", "warehouse", "school", "university",
		             "college", "hospital", "public", "civic", "church", "hotel", "garage", "fire_station"],
		"amenity"::["hospital", "fire_station"]
	]);

	file<geometry> osmfile <- file<geometry>(osm_file(fichier_osm, filtrage));
	geometry shape <- envelope(osmfile);

	map<string, float> vitesse_par_type <- ["motorway"::110.0, "trunk"::90.0, "primary"::50.0,
		"secondary"::50.0, "tertiary"::50.0, "unclassified"::40.0, "residential"::30.0, "living_street"::20.0];
	list<string> grands_axes <- ["motorway", "trunk", "primary", "secondary", "tertiary"];
	list<string> types_doux <- ["footway", "pedestrian", "path", "cycleway"];   // chemins piétons et pistes cyclables

	// =====================================================================
	// 2. TEMPS ET HASARD
	// =====================================================================
	float seed <- 42.0;                  // graine fixe : mêmes accidents dans tous les scénarios
	float step <- 1.0 #s;                // 1 cycle = 1 seconde
	date starting_date <- date([2025, 3, 10, 8, 0, 0]);

	// =====================================================================
	// 3. PARAMÈTRES
	// =====================================================================
	string scenario <- "Circulation normale";
	map<string, int> voitures_par_scenario <- ["Sans circulation"::0, "Circulation normale"::400,
		"Embouteillage"::1200, "Travaux"::500, "Tempête"::400];
	float multiplicateur_trafic <- 1.0;   // adapte le nombre de voitures à la taille de la zone
	float part_gps <- 0.3;                // conducteurs qui évitent les bouchons
	float part_mamies <- 0.1;             // conducteurs qui ne se rangent pas devant une sirène
	int ambulances_par_hopital <- 1;
	int nb_pompiers <- 2;
	float accidents_par_heure <- 20.0;
	float part_accidents_pompiers <- 0.4; // accidents graves : pompiers ; les autres : SAMU
	float duree_sur_place <- 2.0 #mn;     // prise en charge du patient
	float sensibilite_secours <- 0.5;     // 0 = ignore les bouchons, 1 = les subit comme une voiture
	bool avec_feux <- true;
	float duree_feu_vert <- 30.0 #s;
	int nb_zones_bouchon <- 3;
	float rayon_bouchon <- 120.0;         // m
	int nb_chantiers <- 2;
	float rayon_chantier <- 100.0;        // m
	bool sauver_csv <- true;
	int lits_par_hopital <- 6;            // lits d'urgence par hôpital
	float duree_sejour_min <- 60.0;       // min : un patient occupe son lit pendant ce temps
	float occupation_initiale <- 0.6;     // part des lits déjà occupés au début
	int nb_pietons <- 150;
	int nb_velos <- 80;
	int nb_lignes_bus <- 3;
	int bus_par_ligne <- 2;
	int arrets_par_ligne <- 8;
	float duree_arret_bus <- 20.0 #s;
	float rayon_sirene <- 80.0;           // m : une voiture entend la sirène à cette distance et se range
	bool montrer_feux_osm <- true;        // affiche les points "feu" bruts d'OSM (carrés blancs) pour vérifier
	float facteur_tempete <- 0.6;         // Tempête : toutes les vitesses sont multipliées par ce facteur
	float multiplicateur_accidents_tempete <- 2.0;  // Tempête : accidents plus fréquents
	int nb_arbres <- 8;                   // Tempête : routes bloquées par un arbre tombé

	// =====================================================================
	// 4. RÉSEAU, AGENTS PARTICULIERS ET INDICATEURS
	// =====================================================================
	graph g_complet;          // toutes les routes
	graph g_voitures_libre;   // routes ouvertes aux voitures, temps à vide
	graph g_voitures_trafic;  // routes ouvertes aux voitures, temps avec trafic
	graph g_secours;          // routes ouvertes aux secours, temps avec trafic
	list<route> routes_voitures <- [];
	list<route> routes_secours <- [];
	map<route, float> poids_longueur;   // longueur réelle : sert au DÉPLACEMENT (vitesse réaliste)

	caserne caserne_principale;
	list<point> feux_osm <- [];          // feux tricolores réels (highway=traffic_signals)
	float distance_max_feu <- 20.0;      // m : un feu OSM à moins de 20 m d'un vrai carrefour est un feu de carrefour
	float distance_feu_route <- 8.0;     // m : sinon c'est un feu piéton posé sur la route qui passe à moins de 8 m
	int nb_feux_carrefour <- 0;
	int nb_feux_pietons <- 0;
	int nb_feux_ignores <- 0;
	list<point> arbres_tombes <- [];      // Tempête : emplacement des arbres sur la route
	list<point> arrets_bus_osm <- [];     // highway=bus_stop
	list<point> passages_osm <- [];       // highway=crossing (passages piétons sans feu)
	list<geometry> lignes_douces <- [];   // chemins piétons + pistes cyclables
	graph g_doux;                         // réseau des piétons et des vélos (chemins + rues, sauf voies rapides)
	graph g_bus;                          // routes ouvertes aux bus (rues + voies de bus)
	list<route> routes_bus <- [];
	list<rgb> couleurs_lignes <- [#deepskyblue, #gold, #orchid, #springgreen, #coral, #white];
	list<point> centres_bouchon <- [];
	list<point> centres_chantier <- [];

	// accidents tirés à l'avance : identiques dans tous les scénarios
	list<float> acc_heures <- [];
	list<point> acc_lieux <- [];
	list<string> acc_types <- [];
	int prochain_accident <- 0;

	vehicule_secours vehicule_suivi;
	point point_suivi <- {0, 0};

	list<float> arrivee_samu <- [];       // min, de l'appel à l'arrivée sur place
	list<float> arrivee_pompiers <- [];
	list<float> total_samu <- [];         // min, de l'appel à l'arrivée à l'hôpital
	list<float> total_pompiers <- [];
	int nb_accidents <- 0;
	int nb_patients_hopital <- 0;
	int nb_echecs <- 0;
	int nb_gene_mamie <- 0;
	int nb_routes_osm_travaux <- 0;
	int nb_routes_interdites <- 0;
	int nb_redirections <- 0;             // patients emmenés ailleurs car l'hôpital le plus proche est plein

	// =====================================================================
	// 5. INITIALISATION
	// =====================================================================
	init {
		write "Scénario : " + scenario + " | fichier OSM : " + length(osmfile) + " objets";

		// --- 5.1 Lecture des objets OSM
		loop geom over: list<geometry>(osmfile.contents) {
			string highway_str <- string(geom get ("highway"));
			string building_str <- string(geom get ("building"));
			string amenity_str <- string(geom get ("amenity"));
			string crossing_str <- string(geom get ("crossing"));

			// feux tricolores réels : points OSM highway=traffic_signals ou crossing=traffic_signals
			if (length(geom.points) = 1 and (highway_str = "traffic_signals" or crossing_str = "traffic_signals")) {
				add geom.location to: feux_osm;
			} else if (length(geom.points) = 1 and highway_str = "crossing") {
				add geom.location to: passages_osm;          // passage piéton sans feu
			}
			if (length(geom.points) = 1 and highway_str = "bus_stop") {
				add geom.location to: arrets_bus_osm;
			}
			if (amenity_str = "hospital") {
				create hopital { shape <- geom; nom <- string(geom get ("name")); }
			} else if (amenity_str = "fire_station" or building_str = "fire_station") {
				// caserne réelle : point, contour ou bâtiment marqué amenity=fire_station ou building=fire_station
				create caserne { shape <- geom; nom <- string(geom get ("name")); }
			}
			if (building_str != nil and length(geom.points) > 2) {
				create batiment { shape <- (geom.area > 0) ? geom : polygon(geom.points); }
			} else if ((highway_str in types_doux) and length(geom.points) > 1) {
				// chemin piéton ou piste cyclable : pas pour les voitures
				create chemin {
					shape <- (geom.area > 0) ? polyline(geom.points) : geom;
					cyclable <- (highway_str = "cycleway");
				}
			} else if (highway_str != nil and highway_str != "bus_stop" and highway_str != "crossing"
				and highway_str != "traffic_signals" and length(geom.points) > 1) {
				string ms <- string(geom get ("maxspeed"));
				// voie de bus : busway=lane, busway:right/left/both=lane, bus:lanes=...designated..., highway=busway
				string bw <- string(geom get ("busway"));
				string bwr <- string(geom get ("busway:right"));
				string bwl <- string(geom get ("busway:left"));
				string bwb <- string(geom get ("busway:both"));
				string bl <- string(geom get ("bus:lanes"));
				bool bus_ok <- (highway_str = "busway") or (bw in ["lane", "opposite_lane"]) or (bwr = "lane")
					or (bwl = "lane") or (bwb = "lane") or ((bl = nil) ? false : (bl contains "designated"));
				string ln <- string(geom get ("lanes"));
				string acces_str <- string(geom get ("access"));
				string motor_str <- string(geom get ("motor_vehicle"));
				string constr <- string(geom get ("construction"));
				create troncon_osm {
					shape <- (geom.area > 0) ? polyline(geom.points) : geom;
					en_travaux_osm <- (highway_str = "construction");
					if (en_travaux_osm) {
						categorie <- (constr != nil and (constr in vitesse_par_type.keys)) ? constr : "residential";
					} else {
						categorie <- replace(highway_str, "_link", "");
					}
					interdit_voitures <- (acces_str in ["no", "private"]) or (motor_str in ["no", "private"])
						or (highway_str = "busway");
					voie_bus <- bus_ok;
					sens <- string(geom get ("oneway"));
					jonction <- string(geom get ("junction"));
					float vd <- (categorie in vitesse_par_type.keys) ? vitesse_par_type[categorie] : 30.0;
					vmax_kmh <- (ms != nil and is_number(ms)) ? float(ms) : vd;
					voies <- (ln != nil and is_number(ln)) ? max(1, int(ln)) : 1;
				}
			}
		}
		write "Tronçons OSM : " + length(troncon_osm) + ", bâtiments : " + length(batiment)
			+ ", hôpitaux : " + length(hopital) + ", casernes : " + length(caserne) + ", feux OSM : " + length(feux_osm)
			+ ", arrêts de bus : " + length(arrets_bus_osm) + ", passages piétons : " + length(passages_osm)
			+ ", chemins piétons/vélos : " + length(chemin);

		// --- 5.2 Réseau propre : découpage aux intersections, une route par sens de circulation
		list<geometry> lignes <- clean_network(troncon_osm collect each.shape, 3.0, true, true);
		loop l over: lignes {
			point milieu <- (length(l.points) > 2) ? l.points[int(length(l.points) / 2)]
				: ((first(l.points) + last(l.points)) / 2);
			troncon_osm origine <- troncon_osm closest_to milieu;
			bool sens_unique <- (origine.sens in ["yes", "true", "1", "-1"]) or (origine.jonction = "roundabout")
				or (origine.categorie = "motorway");
			list<point> pts <- (origine.sens = "-1") ? reverse(l.points) : l.points;
			create route {
				shape <- polyline(pts);
				categorie <- origine.categorie;
				vmax <- origine.vmax_kmh / 3.6;
				voies <- origine.voies;
				en_travaux_osm <- origine.en_travaux_osm;
				interdit_voitures <- origine.interdit_voitures;
				voie_bus <- origine.voie_bus;
				do initialiser;
			}
			if (not sens_unique) {
				create route {
					shape <- polyline(reverse(pts));
					categorie <- origine.categorie;
					vmax <- origine.vmax_kmh / 3.6;
					voies <- origine.voies;
					en_travaux_osm <- origine.en_travaux_osm;
					interdit_voitures <- origine.interdit_voitures;
					voie_bus <- origine.voie_bus;
					do initialiser;
				}
			}
		}
		// réseau des piétons et des vélos : chemins OSM + rues (pas les voies rapides), dans les deux sens
		list<geometry> doux <- (chemin collect each.shape)
			+ ((troncon_osm where (not (each.categorie in ["motorway", "trunk"]) and not each.en_travaux_osm)) collect each.shape);
		g_doux <- as_edge_graph(clean_network(doux, 3.0, true, true));
		ask troncon_osm { do die; }
		poids_longueur <- route as_map (each::each.longueur);
		write "Routes : " + length(route);

		// --- 5.3 Graphe complet, intersections et routes qui arrivent à chaque intersection
		g_complet <- directed(as_edge_graph(route)) with_weights (route as_map (each::each.temps_libre));
		loop v over: g_complet.vertices {
			create intersection { location <- point(v); }
		}
		ask route {
			noeud_fin <- intersection closest_to point_fin;
			ask noeud_fin { add myself to: entrantes; }
			noeud_debut <- intersection closest_to first(shape.points);
			ask noeud_debut { add myself to: sortantes; }
		}
		// vrai carrefour = au moins 3 rues différentes s'y rejoignent (pas un simple raccord entre deux tronçons)
		ask intersection {
			list<point> voisins <- remove_duplicates((entrantes collect first(each.shape.points)) + (sortantes collect last(each.shape.points)));
			vrai_carrefour <- length(voisins) >= 3;
		}

		// --- 5.4 Hôpitaux et caserne (fictifs si absents de la zone)
		if (empty(hopital)) {
			write "ATTENTION : aucun hôpital dans la zone OSM, un hôpital fictif est placé au centre.";
			create hopital {
				shape <- circle(40.0) at_location ((intersection closest_to world.location).location);
				nom <- "Hôpital fictif";
			}
		}
		// un même site peut être décrit par plusieurs objets OSM proches : on n'en garde qu'un
		list<hopital> hopitaux_gardes <- [];
		loop h over: list(hopital) {
			if (empty(hopitaux_gardes where ((each.location distance_to h.location) < 200.0))) { add h to: hopitaux_gardes; }
		}
		ask (hopital where not (each in hopitaux_gardes)) { do die; }
		ask hopital {
			if (nom = nil or nom = "" or nom = "nil") { nom <- "Hôpital"; }
			acces <- (intersection closest_to self).location;
		}
		// même chose pour les casernes (bâtiment + point "amenity" du même site)
		list<caserne> casernes_gardees <- [];
		loop c over: list(caserne) {
			if (empty(casernes_gardees where ((each.location distance_to c.location) < 200.0))) { add c to: casernes_gardees; }
		}
		ask (caserne where not (each in casernes_gardees)) { do die; }
		if (empty(caserne)) {
			// La vraie caserne n'est pas dans le fichier OSM : on la place à ses vraies coordonnées
			// (Centre de secours principal de Brest, 17 rue Amiral Romain-Desfossés).
			// Si elle est hors de la carte, elle est mise au carrefour de la carte le plus proche.
			point p <- to_GAMA_CRS({-4.4764, 48.4269}, "EPSG:4326").location;
			bool dans_carte <- world.shape covers p;
			create caserne {
				shape <- circle(30.0) at_location (dans_carte ? p : (intersection closest_to p).location);
				nom <- "Centre de secours principal de Brest";
			}
			write "ATTENTION : pas de caserne dans le fichier OSM. Caserne placée aux coordonnées réelles du "
				+ "Centre de secours principal de Brest" + (dans_carte ? "." : " (hors de la carte : placée au bord le plus proche). Agrandissez l'export OSM.");
		}
		ask caserne {
			if (nom = nil or nom = "" or nom = "nil") { nom <- "Caserne"; }
			acces <- (intersection closest_to self).location;
		}
		caserne_principale <- caserne closest_to world.location;
		write "Hôpitaux : " + (hopital collect each.nom) + " | casernes : " + (caserne collect each.nom);

		// --- 5.5 Accidents tirés à l'avance (avant tout autre tirage) : mêmes accidents partout
		float t <- 60.0;
		loop i from: 0 to: 199 {
			t <- t + rnd(0.3, 1.7) * 3600.0 / max(0.1, accidents_par_heure);
			add t to: acc_heures;
			add one_of(intersection).location to: acc_lieux;
			add (flip(part_accidents_pompiers) ? "pompiers" : "SAMU") to: acc_types;
		}

		// --- 5.6 Scénarios qui modifient la voirie
		nb_routes_osm_travaux <- route count each.en_travaux_osm;
		nb_routes_interdites <- route count each.interdit_voitures;
		ask (route where each.en_travaux_osm) { fermee <- true; }    // chantiers réels renseignés dans OSM
		list<route> axes <- route where (each.categorie in grands_axes and not each.fermee);
		if (empty(axes)) { axes <- list(route); }
		float rayon_centre <- 0.35 * min(world.shape.width, world.shape.height);
		list<route> axes_centraux <- axes where ((each distance_to world.location) < rayon_centre);
		if (empty(axes_centraux)) { axes_centraux <- axes; }

		if (scenario = "Embouteillage") {
			// zones saturées sur les grands axes du centre : capacité divisée par 5
			loop times: nb_zones_bouchon {
				point c <- one_of(axes_centraux).location;
				add c to: centres_bouchon;
				ask (route where ((each distance_to c) < rayon_bouchon)) {
					capacite <- capacite / 5.0;
					en_bouchon <- true;
				}
			}
			write "Embouteillage : " + (route count each.en_bouchon) + " tronçons saturés";
		}
		if (scenario = "Tempête") {
			// vent et pluie : toutes les routes sont plus lentes
			ask route {
				vmax <- vmax * facteur_tempete;
				temps_libre <- longueur / vmax;
				temps_trafic <- temps_libre;
			}
			// arbres tombés : la route est bloquée dans les deux sens
			loop times: nb_arbres {
				route r <- one_of(route where (not each.fermee and each.longueur > 30.0));
				if (r != nil) {
					point a <- first(r.shape.points);
					point b <- last(r.shape.points);
					add r.location to: arbres_tombes;
					ask (route where ((first(each.shape.points) = a and last(each.shape.points) = b)
						or (first(each.shape.points) = b and last(each.shape.points) = a))) {
						fermee <- true;
						arbre <- true;
					}
				}
			}
			write "Tempête : vitesses x" + facteur_tempete + ", accidents x" + multiplicateur_accidents_tempete
				+ ", " + length(arbres_tombes) + " arbres sur la route (" + (route count each.arbre) + " tronçons bloqués)";
		}
		if (scenario = "Travaux") {
			// chantiers simulés sur des grands axes du centre : routes fermées à tous
			loop times: nb_chantiers {
				point c <- one_of(axes_centraux).location;
				add c to: centres_chantier;
				ask (route where ((each distance_to c) < rayon_chantier)) { fermee <- true; }
			}
			write "Travaux : " + (route count each.fermee) + " tronçons fermés (dont " + nb_routes_osm_travaux + " en travaux dans OSM)";
		}

		// --- 5.7 Graphes : voitures (sans routes fermées ni interdites), secours (sans routes fermées)
		routes_secours <- route where (not each.fermee);
		routes_voitures <- routes_secours where (not each.interdit_voitures);
		g_voitures_libre <- directed(as_edge_graph(routes_voitures)) with_weights (routes_voitures as_map (each::each.temps_libre));
		g_voitures_trafic <- directed(as_edge_graph(routes_voitures)) with_weights (routes_voitures as_map (each::each.temps_trafic));
		g_secours <- directed(as_edge_graph(routes_secours)) with_weights (routes_secours as_map (each::each.temps_trafic));
		routes_bus <- routes_secours where ((not each.interdit_voitures) or each.voie_bus);
		g_bus <- directed(as_edge_graph(routes_bus)) with_weights (routes_bus as_map (each::each.temps_trafic));
		ask intersection { ouverte <- not empty(entrantes where (not each.fermee)); }

		// --- 5.8 Feux tricolores RÉELS (OSM), placés là où OSM les met :
		//   - point "feu" à moins de 20 m d'un VRAI carrefour (3 rues ou plus) -> feu de carrefour :
		//     toutes les rues qui arrivent au carrefour s'arrêtent (2 phases : est-ouest / nord-sud).
		//     Les feux OSM d'un même carrefour (un par voie d'arrivée) donnent un seul feu ;
		//   - sinon (passage piéton à feux au milieu d'une rue) -> feu posé à l'endroit exact,
		//     sur la rue qui passe à moins de 8 m ; les voitures s'arrêtent juste avant.
		if (avec_feux) {
			list<intersection> carrefours <- intersection where each.vrai_carrefour;
			list<intersection> carrefours_feux <- [];
			list<point> feux_pietons <- [];
			loop p over: feux_osm {
				intersection n <- carrefours closest_to p;
				if (n != nil and (n distance_to p) <= distance_max_feu) {
					if (not (n in carrefours_feux)) { add n to: carrefours_feux; }
				} else {
					list<route> rues <- route where ((each distance_to p) < distance_feu_route);
					if (empty(rues)) {
						nb_feux_ignores <- nb_feux_ignores + 1;
					} else if (empty(feux_pietons where ((each distance_to p) < 15.0))) {
						add p to: feux_pietons;
						create feu returns: nouveaux { location <- p; feu_pieton <- true; decalage <- rnd(0.0, 3 * duree_feu_vert); }
						feu f <- first(nouveaux);
						ask rues {
							feu_milieu <- f;
							dist_feu_fin <- f.location distance_to point_fin;
						}
					}
				}
			}
			ask carrefours_feux {
				create feu returns: nouveaux { location <- myself.location; decalage <- rnd(0.0, 2 * duree_feu_vert); }
				feu f <- first(nouveaux);
				ask entrantes {
					feu_fin <- f;
					point a <- shape.points[length(shape.points) - 2];
					// deux groupes de feux : axe plutôt est-ouest (0) ou plutôt nord-sud (1)
					groupe <- (abs(point_fin.x - a.x) >= abs(point_fin.y - a.y)) ? 0 : 1;
				}
			}
			nb_feux_carrefour <- length(carrefours_feux);
			nb_feux_pietons <- length(feux_pietons);
			if (empty(feux_osm)) {
				write "ATTENTION : aucun feu tricolore (highway=traffic_signals) dans le fichier OSM : pas de feux.";
			}
			write "Feux OSM : " + length(feux_osm) + " points -> " + nb_feux_carrefour + " carrefours à feux + "
				+ nb_feux_pietons + " feux piétons (" + nb_feux_ignores + " ignorés : loin de toute route)";
		}

		// --- 5.8 bis Passages piétons OSM (sans feu) : posés à l'endroit exact, sur les rues à moins de 6 m.
		//     Une voiture s'arrête avant le passage si un piéton est dessus (à moins de 6 m).
		list<point> passages_crees <- [];
		loop p over: passages_osm {
			list<route> rues <- route where ((each distance_to p) < 6.0);
			if (not empty(rues) and empty(passages_crees where ((each distance_to p) < 10.0))) {
				add p to: passages_crees;
				create passage_pieton returns: nouveaux { location <- p; }
				passage_pieton pp <- first(nouveaux);
				ask rues {
					add pp to: passages;
					add (pp.location distance_to point_fin) to: dist_passages;
				}
			}
		}
		write "Passages piétons : " + length(passages_osm) + " dans OSM -> " + length(passage_pieton) + " sur les rues";

		// --- 5.9 Circulation et véhicules de secours
		int nb_voitures <- int(voitures_par_scenario[scenario] * multiplicateur_trafic);
		create voiture number: nb_voitures;
		ask hopital {
			create vehicule_secours number: ambulances_par_hopital {
				service <- "SAMU";
				base <- myself.acces;
				location <- base;
			}
		}
		// pompiers répartis entre les casernes réelles (la plus centrale en premier)
		list<caserne> casernes_triees <- caserne sort_by (each distance_to world.location);
		create vehicule_secours number: nb_pompiers {
			service <- "pompiers";
			base <- casernes_triees[int(self) mod length(casernes_triees)].acces;
			location <- base;
			vitesse_max <- 60 / 3.6;
		}
		write "Voitures : " + nb_voitures + " | ambulances : " + (vehicule_secours count (each.service = "SAMU"))
			+ " | pompiers : " + nb_pompiers;
		// lits des hôpitaux (tirés APRÈS les accidents : les accidents restent identiques)
		ask hopital {
			lits <- lits_par_hopital;
			loop times: int(lits * occupation_initiale) { add rnd(0.0, duree_sejour_min * 60.0) to: sorties; }
			complet <- length(sorties) >= lits;
		}
		// piétons et vélos sur le réseau doux
		create pieton number: nb_pietons;
		create velo number: nb_velos;

		// bus : arrêts OSM (un seul arrêt gardé pour les deux côtés de la rue), puis lignes d'arrêts proches
		loop p over: arrets_bus_osm {
			if (empty(arret_bus where ((each.location distance_to p) < 40.0))) {
				create arret_bus { location <- p; acces <- (intersection where each.ouverte) closest_to p; }
			}
		}
		if (empty(arret_bus)) {
			write "ATTENTION : aucun arrêt de bus (highway=bus_stop) dans le fichier OSM : pas de bus.";
		} else if (nb_lignes_bus > 0) {
			loop i from: 1 to: nb_lignes_bus {
				list<arret_bus> trajet <- [one_of(arret_bus)];
				list<geometry> morceaux <- [];   // le vrai trajet du bus, rue par rue (pas de ligne droite)
				loop times: arrets_par_ligne - 1 {
					arret_bus dernier <- last(trajet);
					list<arret_bus> candidats <- (arret_bus where (not (each in trajet)
						and (each distance_to dernier) > 150.0 and (each distance_to dernier) < 900.0))
						sort_by (each distance_to dernier);
					// arrêt suivant : le plus proche qu'on peut rejoindre par la route sans grand détour
					// (évite de traverser la Penfeld : un arrêt de l'autre côté de l'eau demande un long détour)
					arret_bus suivant <- nil;
					loop c over: candidats {
						if (suivant = nil) {
							path chemin_bus <- path_between(g_bus, dernier.acces.location, c.acces.location);
							if (chemin_bus != nil and not empty(chemin_bus.edges)
								and chemin_bus.shape.perimeter < 2.0 * (dernier distance_to c) + 150.0) {
								suivant <- c;
								add chemin_bus.shape to: morceaux;
							}
						}
					}
					if (suivant != nil) { add suivant to: trajet; }
				}
				if (length(trajet) > 1) {
					create ligne_bus returns: nouvelles {
						numero <- i;
						arrets <- trajet;
						trace_route <- morceaux;
						couleur <- couleurs_lignes[(i - 1) mod length(couleurs_lignes)];
					}
					ligne_bus lb <- first(nouvelles);
					loop k from: 0 to: bus_par_ligne - 1 {
						create bus {
							ligne <- lb;
							prochain <- int(k * length(lb.arrets) / bus_par_ligne) mod length(lb.arrets);
							location <- lb.arrets[prochain].acces.location;
						}
					}
				}
			}
			write "Bus : " + length(arret_bus) + " arrêts, " + length(ligne_bus) + " lignes, " + length(bus) + " bus, "
				+ (route count each.voie_bus) + " tronçons avec voie de bus";
		}
		point_suivi <- world.location;
	}

	// =====================================================================
	// 6. DYNAMIQUE GLOBALE
	// =====================================================================
	reflex mise_a_jour_routes {
		ask routes_secours { do mettre_a_jour; }
	}

	// les GPS (voitures "GPS" et secours) voient le trafic toutes les 30 s
	reflex mise_a_jour_gps when: every(30 #cycles) {
		g_voitures_trafic <- g_voitures_trafic with_weights (routes_voitures as_map (each::each.temps_trafic));
		g_secours <- g_secours with_weights (routes_secours as_map (each::each.temps_trafic));
		g_bus <- g_bus with_weights (routes_bus as_map (each::each.temps_trafic));
	}

	// Tempête : les MÊMES accidents arrivent, mais plus vite (x2 par défaut) -> plus d'accidents par heure
	reflex nouvel_accident when: prochain_accident < length(acc_heures)
		and time >= acc_heures[prochain_accident] / ((scenario = "Tempête") ? multiplicateur_accidents_tempete : 1.0) {
		point p <- acc_lieux[prochain_accident];
		intersection n <- intersection closest_to p;
		if (not n.ouverte) { n <- (intersection where each.ouverte) closest_to p; }
		string s <- acc_types[prochain_accident];
		if (s = "pompiers" and nb_pompiers = 0) { s <- "SAMU"; }
		if (s = "SAMU" and (vehicule_secours count (each.service = "SAMU")) = 0) { s <- "pompiers"; }
		create accident {
			location <- n.location;
			service_demande <- s;
			heure_appel <- time;
		}
		nb_accidents <- nb_accidents + 1;
		prochain_accident <- prochain_accident + 1;
	}

	// la caméra de suivi suit un véhicule de secours en mission
	reflex suivi {
		bool changer <- (vehicule_suivi = nil);
		if (not changer) { changer <- not vehicule_suivi.en_mission; }
		if (changer) {
			list<vehicule_secours> actifs <- vehicule_secours where each.en_mission;
			vehicule_suivi <- empty(actifs) ? nil : first(actifs);
		}
		if (vehicule_suivi != nil) { point_suivi <- vehicule_suivi.location; }
	}

	action enregistrer_arrivee (string s, float d) {
		if (s = "SAMU") { add d to: arrivee_samu; } else { add d to: arrivee_pompiers; }
	}

	action enregistrer_patient (string s, string hop, float arrivee, float total) {
		if (s = "SAMU") { add total to: total_samu; } else { add total to: total_pompiers; }
		nb_patients_hopital <- nb_patients_hopital + 1;
		write "[" + string(current_date) + "] " + s + " -> " + hop + " : sur place en " + (arrivee with_precision 1)
			+ " min, à l'hôpital en " + (total with_precision 1) + " min";
		if (sauver_csv) {
			save [scenario, nb_patients_hopital, s, hop, arrivee, total, string(current_date)]
				to: "../results/missions_secours.csv" format: "csv" rewrite: false;
		}
	}
}

// =========================================================================
// AGENTS FIXES
// =========================================================================

species troncon_osm {
	string categorie;
	string sens;
	string jonction;
	float vmax_kmh <- 50.0;
	int voies <- 1;
	bool en_travaux_osm <- false;
	bool interdit_voitures <- false;
	bool voie_bus <- false;
}

species chemin {
	bool cyclable <- false;
	aspect defaut {
		draw shape color: cyclable ? rgb(40, 160, 70) : rgb(110, 110, 120) width: 1.0;
	}
}

species route {
	string categorie;
	float vmax <- 50 / 3.6;       // m/s
	int voies <- 1;
	float longueur <- 1.0;        // m
	float capacite <- 1.0;        // véhicules
	float charge <- 0.0;          // véhicules déclarés pendant le pas de temps
	float charge_prec <- 0.0;
	float facteur_vitesse <- 1.0;
	float temps_libre <- 1.0;     // s
	float temps_trafic <- 1.0;    // s
	point point_fin;
	intersection noeud_fin;
	feu feu_fin;                  // feu tricolore au bout de la route (ou nil)
	feu feu_milieu;               // feu piéton au milieu de la route (ou nil)
	float dist_feu_fin <- 0.0;    // distance entre le feu piéton et le bout de la route
	intersection noeud_debut;
	int groupe <- 0;              // groupe de feu (0 ou 1)
	bool fermee <- false;         // travaux
	bool en_travaux_osm <- false; // highway=construction dans OSM
	bool interdit_voitures <- false; // access=no / motor_vehicle=no dans OSM
	bool en_bouchon <- false;
	bool arbre <- false;          // Tempête : bloquée par un arbre tombé
	bool voie_bus <- false;       // voie réservée aux bus (OSM) : bus et secours n'y subissent pas les bouchons
	list<passage_pieton> passages <- [];
	list<float> dist_passages <- [];   // distance de chaque passage piéton au bout de la route

	action initialiser {
		longueur <- max(1.0, shape.perimeter);
		capacite <- max(1.0, voies * longueur / 12.0);   // ~ 1 véhicule tous les 12 m par voie
		temps_libre <- longueur / vmax;
		temps_trafic <- temps_libre;
		point_fin <- last(shape.points);
	}

	// règle locale (loi BPR) : la vitesse ne dépend que de la charge de CETTE route
	action mettre_a_jour {
		charge_prec <- charge;
		float ratio <- charge / capacite;
		facteur_vitesse <- max(0.05, 1.0 / (1.0 + 0.15 * (ratio ^ 4)));
		temps_trafic <- temps_libre / facteur_vitesse;
		charge <- 0.0;
	}

	aspect defaut {
		// gris = vide, vert = fluide, jaune = ralenti, rouge = bloqué, magenta = fermé,
		// bleu foncé = interdit aux voitures (ouvert aux secours)
		float r <- min(1.0, (1.0 - facteur_vitesse) * 2.0);
		rgb c <- (charge_prec = 0) ? rgb(90, 90, 90) : rgb(int(255 * min(1.0, 2 * r)), int(255 * min(1.0, 2 - 2 * r)), 0);
		if (interdit_voitures) { c <- rgb(60, 60, 160); }
		if (voie_bus and charge_prec = 0) { c <- rgb(30, 90, 150); }
		if (fermee) { c <- #magenta; }
		draw shape color: c width: fermee ? 4.0 : ((categorie in grands_axes) ? 2.5 : 1.2);
	}
}

species intersection {
	list<route> entrantes <- [];
	list<route> sortantes <- [];
	bool vrai_carrefour <- false;
	bool ouverte <- true;
}

species feu {
	float decalage <- 0.0;
	int phase <- 0;    // carrefour : groupe qui a le vert, 0 (est-ouest) ou 1 (nord-sud) ; piéton : 0 = vert voitures
	bool feu_pieton <- false;

	reflex changer {
		if (feu_pieton) {
			// feu piéton : vert pour les voitures 2/3 du temps, rouge 1/3
			phase <- (((time + decalage) mod (3 * duree_feu_vert)) < 2 * duree_feu_vert) ? 0 : 1;
		} else {
			phase <- int((time + decalage) / duree_feu_vert) mod 2;
		}
	}

	aspect defaut {
		if (feu_pieton) {
			draw circle(5.0) color: (phase = 0) ? #lime : #red border: #white;
		} else {
			draw circle(5.0) at: location + {-4.0, 0.0} color: (phase = 0) ? #lime : #red border: #black;
			draw circle(5.0) at: location + {4.0, 0.0} color: (phase = 1) ? #lime : #red border: #black;
		}
	}
}

species passage_pieton {
	bool occupe <- false;
	reflex verifier { occupe <- not empty(pieton at_distance 6.0); }
	aspect defaut {
		// bandes blanches ; jaunes quand un piéton traverse
		rgb c <- occupe ? #yellow : #white;
		draw rectangle(9.0, 1.6) at: location + {0.0, -3.0} color: c;
		draw rectangle(9.0, 1.6) at: location color: c;
		draw rectangle(9.0, 1.6) at: location + {0.0, 3.0} color: c;
	}
}

species arret_bus {
	intersection acces;
	aspect defaut {
		// arrêt de bus : panneau bleu avec un "B" blanc
		draw square(16.0) color: #dodgerblue border: #white;
		draw "B" at: location + {-4.0, 5.0} color: #white font: font("SansSerif", 12, #bold);
	}
}

species ligne_bus {
	int numero;
	list<arret_bus> arrets <- [];
	list<geometry> trace_route <- [];   // trajet réel sur les rues (calculé avec path_between sur g_bus)
	rgb couleur;
	aspect defaut {
		loop g over: trace_route { draw g color: couleur width: 3.0; }
		draw "Ligne " + numero at: first(arrets).location + {12.0, -12.0} color: couleur font: font("SansSerif", 14, #bold);
	}
}

species batiment {
	aspect defaut {
		draw shape color: rgb(55, 55, 65);
	}
}

species hopital {
	string nom;
	point acces;
	int nb_patients <- 0;
	int lits <- 6;
	list<float> sorties <- [];   // heure de sortie de chaque patient hospitalisé (1 par lit occupé)
	bool complet <- false;

	// les patients guéris libèrent leur lit
	reflex liberer_lits {
		sorties <- sorties where (each > time);
		complet <- length(sorties) >= lits;
	}

	action admettre {
		add time + duree_sejour_min * 60.0 to: sorties;
		nb_patients <- nb_patients + 1;
		complet <- length(sorties) >= lits;
	}

	aspect defaut {
		draw circle(35.0) at: location color: complet ? #red : #white border: #red;
		draw rectangle(42.0, 12.0) at: location color: complet ? #white : #red;
		draw rectangle(12.0, 42.0) at: location color: complet ? #white : #red;
		draw nom + " : " + length(sorties) + "/" + lits + " lits" + (complet ? " (PLEIN)" : "")
			at: location + {40.0, -20.0} color: complet ? #red : #white;
	}
}

species caserne {
	string nom;
	point acces;

	aspect defaut {
		draw square(50.0) at: location color: #red border: #yellow;
		draw "18" at: location + {-10.0, 8.0} color: #white font: font("SansSerif", 20, #bold);
		draw nom at: location + {35.0, -20.0} color: #orange;
	}
}

species accident {
	string service_demande;   // "SAMU" ou "pompiers"
	float heure_appel;
	vehicule_secours pris_par;
	bool secours_sur_place <- false;

	aspect defaut {
		rgb c <- (service_demande = "pompiers") ? #orange : #yellow;
		draw triangle(34.0) color: c border: #red;
		draw "!" at: location + {-3.0, 8.0} color: #red font: font("SansSerif", 18, #bold);
		draw (secours_sur_place ? "prise en charge" : ((pris_par = nil) ? "en attente" : "secours en route"))
			at: location + {22.0, 0.0} color: c;
	}
}

// =========================================================================
// AGENTS MOBILES
// =========================================================================

species vehicule skills: [moving] {
	float vitesse_max <- 50 / 3.6;   // m/s
	float sensibilite <- 1.0;        // 1 = subit toute la congestion, 0 = aucune
	bool prioritaire <- false;       // véhicule de secours
	point cible;
	bool recalcul <- true;
	int bloque <- 0;
	bool attente_feu <- false;
	float vitesse_voulue <- 0.0;
	float dernier_pas <- 0.0;        // distance parcourue au dernier pas
	bool utilise_voie_bus <- false;  // bus et secours : pas de bouchon sur une voie de bus

	// vitesse décidée localement, à partir de la seule route où se trouve l'agent
	action calculer_vitesse {
		float v <- vitesse_max;
		if (current_edge != nil) {
			route r <- route(current_edge);
			float limite <- prioritaire ? r.vmax * 1.3 : r.vmax;   // les secours peuvent dépasser la limite
			if (utilise_voie_bus and r.voie_bus) {
				v <- min(v, limite);    // voie de bus : on double la file de voitures
			} else {
				v <- min(v, limite) * (1.0 - sensibilite * (1.0 - r.facteur_vitesse));
			}
		}
		vitesse_voulue <- max(0.5, v);
	}

	// avance vers la cible, respecte les feux et se déclare sur la route empruntée.
	// move_weights = longueur réelle : le déplacement se fait à la vitesse demandée
	// (les poids "temps" du graphe ne servent qu'à choisir l'itinéraire)
	action avancer (graph reseau) {
		point avant <- location;
		bool rouge <- false;
		if (current_edge != nil) {
			route r <- route(current_edge);
			if (r.feu_fin != nil and r.feu_fin.phase != r.groupe and (location distance_to r.point_fin) < 15.0) {
				rouge <- true;
			}
			// feu piéton : on s'arrête dans les 15 m avant le feu (pas après)
			if (r.feu_milieu != nil and r.feu_milieu.phase = 1) {
				float d <- location distance_to r.point_fin;
				if (d > r.dist_feu_fin and (d - r.dist_feu_fin) < 15.0) { rouge <- true; }
			}
			// passage piéton occupé : on cède le passage (s'arrêter dans les 12 m avant)
			int k <- 0;
			loop pp over: r.passages {
				if (pp.occupe) {
					float d2 <- location distance_to r.point_fin;
					if (d2 > r.dist_passages[k] and (d2 - r.dist_passages[k]) < 12.0) { rouge <- true; }
				}
				k <- k + 1;
			}
		}
		attente_feu <- rouge and not prioritaire;
		if (rouge and prioritaire) { vitesse_voulue <- vitesse_voulue * 0.4; }   // passe au rouge prudemment
		if (not attente_feu) {
			do goto target: cible on: reseau speed: vitesse_voulue recompute_path: recalcul move_weights: poids_longueur;
			recalcul <- false;
		}
		if (current_edge != nil) {
			route r2 <- route(current_edge);
			r2.charge <- r2.charge + 1.0;
		}
		dernier_pas <- avant distance_to location;
	}
}

species voiture parent: vehicule {
	string strategie;        // "habitude" ou "GPS"
	bool mamie <- false;     // ne comprend pas qu'il faut se ranger
	bool se_range <- false;
	float depart <- 0.0;

	init {
		strategie <- flip(part_gps) ? "GPS" : "habitude";
		mamie <- flip(part_mamies);
		vitesse_max <- (mamie ? rnd(25.0, 35.0) : rnd(40.0, 55.0)) / 3.6;
		location <- one_of(intersection).location;
		depart <- rnd(0.0, 60.0);
	}

	reflex choisir_destination when: cible = nil and time >= depart {
		cible <- one_of(intersection).location;
		recalcul <- true;
	}

	reflex rouler when: cible != nil {
		do calculer_vitesse;
		// interaction locale : sirène à moins de rayon_sirene (80 m) -> on se range (sauf les "mamies")
		se_range <- false;
		if (not empty((vehicule_secours at_distance rayon_sirene) where each.en_mission)) {
			if (mamie) {
				vitesse_voulue <- vitesse_voulue * 0.6;
			} else {
				se_range <- true;
				vitesse_voulue <- vitesse_voulue * 0.1;
			}
		}
		if (strategie = "GPS" and (cycle mod 60 = 0)) { recalcul <- true; }
		do avancer(reseau: (strategie = "GPS") ? g_voitures_trafic : g_voitures_libre);
		if ((location distance_to cible) < 1.0) {
			cible <- nil;
			depart <- time + rnd(5.0, 60.0);
		} else if (dernier_pas < 0.01 and not attente_feu) {
			bloque <- bloque + 1;
			if (bloque > 60) {   // destination inaccessible (sens uniques, travaux)
				location <- one_of(intersection).location;
				cible <- nil;
				bloque <- 0;
			}
		} else {
			bloque <- 0;
		}
	}

	aspect defaut {
		if (se_range) {
			// voiture qui se range : vert vif, plus grosse, décalée de 14 m sur le côté droit
			point decal <- {cos(heading + 90) * 14.0, sin(heading + 90) * 14.0};
			draw line([location, location + decal]) color: #lime width: 1.0;
			draw rectangle(14.0, 7.0) at: location + decal rotate: heading color: #lime border: #black;
		} else {
			rgb c <- mamie ? #pink : ((strategie = "GPS") ? #yellow : rgb(255, 240, 200));
			draw rectangle(8.0, 4.0) rotate: heading color: c;
		}
	}
}

species bus parent: vehicule {
	ligne_bus ligne;
	int prochain <- 0;       // indice du prochain arrêt
	int sens <- 1;           // 1 = aller, -1 = retour
	float fin_arret <- -1.0;
	bool se_range <- false;

	init {
		vitesse_max <- 45 / 3.6;
		utilise_voie_bus <- true;
	}

	reflex rouler when: time >= fin_arret {
		cible <- ligne.arrets[prochain].acces.location;
		do calculer_vitesse;
		// le bus aussi se range devant une sirène
		se_range <- not empty((vehicule_secours at_distance rayon_sirene) where each.en_mission);
		if (se_range) { vitesse_voulue <- vitesse_voulue * 0.1; }
		do avancer(reseau: g_bus);
		if ((location distance_to cible) < 1.0) {
			// arrêt : montée et descente des voyageurs, puis arrêt suivant (aller-retour sur la ligne)
			fin_arret <- time + duree_arret_bus;
			if (prochain + sens >= length(ligne.arrets) or prochain + sens < 0) { sens <- -sens; }
			prochain <- prochain + sens;
			recalcul <- true;
			bloque <- 0;
		} else if (dernier_pas < 0.01 and not attente_feu) {
			bloque <- bloque + 1;
			if (bloque > 120) {   // arrêt inaccessible : on passe au suivant
				location <- cible;
				bloque <- 0;
			}
		} else {
			bloque <- 0;
		}
	}

	aspect defaut {
		point decal <- se_range ? {cos(heading + 90) * 12.0, sin(heading + 90) * 12.0} : {0.0, 0.0};
		draw rectangle(26.0, 9.0) at: location + decal rotate: heading color: ligne.couleur border: #white;
		draw "BUS" at: location + decal + {-9.0, 4.0} color: #black font: font("SansSerif", 9, #bold);
	}
}

species velo skills: [moving] {
	float vitesse <- 4.5;
	point cible;
	bool se_range <- false;

	init {
		vitesse <- rnd(3.5, 5.5) * ((scenario = "Tempête") ? facteur_tempete : 1.0);
		location <- point(one_of(g_doux.vertices));
	}

	reflex rouler {
		if (cible = nil or (location distance_to cible) < 1.0) { cible <- point(one_of(g_doux.vertices)); }
		se_range <- not empty((vehicule_secours at_distance rayon_sirene) where each.en_mission);
		do goto target: cible on: g_doux speed: (se_range ? vitesse * 0.3 : vitesse);
	}

	aspect defaut {
		// vélo : triangle vert qui pointe dans le sens de la marche
		draw triangle(9.0) rotate: heading + 90 color: se_range ? #lime : rgb(40, 220, 120) border: #black;
	}
}

species pieton skills: [moving] {
	float vitesse <- 1.4;
	point cible;

	init {
		vitesse <- rnd(1.1, 1.6) * ((scenario = "Tempête") ? facteur_tempete : 1.0);
		location <- point(one_of(g_doux.vertices));
	}

	reflex marcher {
		if (cible = nil or (location distance_to cible) < 1.0) { cible <- point(one_of(g_doux.vertices)); }
		do goto target: cible on: g_doux speed: vitesse;
	}

	aspect defaut {
		// piéton : rond blanc cerclé de noir
		draw circle(4.0) color: #white border: #black;
	}
}

species vehicule_secours parent: vehicule {
	string service;                  // "SAMU" ou "pompiers"
	string etat <- "disponible";     // disponible, vers_accident, sur_place, vers_hopital, retour_base
	bool en_mission <- false update: etat in ["vers_accident", "vers_hopital"];
	bool patient_a_bord <- false;
	point base;
	accident mission;
	hopital hopital_dest;
	bool redirige <- false;          // vrai si l'hôpital le plus proche était plein
	float heure_appel_mission <- 0.0;
	float arrivee_mission <- 0.0;
	float fin_sur_place <- 0.0;
	list<point> trace <- [];
	image_file icone_amb_vide <- image_file("../includes/ambulance_vide.png");
	image_file icone_pomp_vide <- image_file("../includes/pompier_vide.png");

	init {
		prioritaire <- true;
		utilise_voie_bus <- true;
		vitesse_max <- 70 / 3.6;
		sensibilite <- sensibilite_secours;
	}

	// choix décentralisé : chaque véhicule libre prend l'accident non attribué le plus proche.
	// Les pompiers qui rentrent à la caserne peuvent être redirigés.
	reflex choisir_mission when: etat = "disponible" or (service = "pompiers" and etat = "retour_base") {
		list<accident> libres <- accident where (each.pris_par = nil and each.service_demande = service);
		if (not empty(libres)) {
			mission <- libres closest_to self;
			mission.pris_par <- self;
			heure_appel_mission <- mission.heure_appel;
			etat <- "vers_accident";
			cible <- mission.location;
			recalcul <- true;
			trace <- [location];
			bloque <- 0;
		}
	}

	reflex rouler when: etat in ["vers_accident", "vers_hopital", "retour_base"] {
		// l'hôpital visé est devenu plein pendant le trajet : on part vers le suivant
		if (etat = "vers_hopital" and hopital_dest != nil and hopital_dest.complet) {
			hopital ancien <- hopital_dest;
			do choisir_hopital;
			if (hopital_dest != nil and hopital_dest != ancien) {
				nb_redirections <- nb_redirections + 1;
				write service + " : " + ancien.nom + " est plein pendant le trajet, direction " + hopital_dest.nom;
				cible <- hopital_dest.acces;
				recalcul <- true;
			} else {
				hopital_dest <- ancien;   // tous les hôpitaux sont pleins : on garde la destination
			}
		}
		if (cycle mod 30 = 0) { recalcul <- true; }   // GPS : itinéraire recalculé avec le trafic
		do calculer_vitesse;
		// interaction locale : voitures juste devant sur la même route
		if (en_mission and current_edge != nil) {
			route r <- route(current_edge);
			list<voiture> devant <- (voiture at_distance 25.0) where (each.current_edge = current_edge
				and not each.se_range and (each.location distance_to r.point_fin) < (location distance_to r.point_fin));
			if (not empty(devant where each.mamie)) {
				vitesse_voulue <- vitesse_voulue * 0.35;   // une "mamie" ne se range pas : on reste derrière
				nb_gene_mamie <- nb_gene_mamie + 1;
			} else if (not empty(devant)) {
				vitesse_voulue <- vitesse_voulue * 0.7;    // la voiture est en train de se ranger
			}
		}
		do avancer(reseau: g_secours);
		if (en_mission and (cycle mod 3 = 0)) { add location to: trace; }
		if ((location distance_to cible) < 1.0) {
			do arrivee;
		} else if (dernier_pas < 0.01 and not attente_feu) {
			bloque <- bloque + 1;
			if (bloque > 60) { do abandon; }
		} else {
			bloque <- 0;
		}
	}

	reflex prise_en_charge when: etat = "sur_place" and time >= fin_sur_place {
		ask mission { do die; }
		mission <- nil;
		patient_a_bord <- true;
		do choisir_hopital;
		if (redirige) {
			nb_redirections <- nb_redirections + 1;
			write service + " : l'hôpital le plus proche est plein, direction " + hopital_dest.nom;
		}
		if (hopital_dest = nil) {
			do abandon;
		} else {
			etat <- "vers_hopital";
			cible <- hopital_dest.acces;
			recalcul <- true;
			trace <- [location];
		}
	}

	// l'hôpital le plus rapide à rejoindre avec le trafic actuel ET qui a un lit libre
	action choisir_hopital {
		hopital_dest <- nil;
		hopital plus_rapide <- nil;
		float meilleur <- -1.0;
		float meilleur_tous <- -1.0;
		loop h over: hopital {
			path p <- path_between(g_secours, location, h.acces);
			if (p != nil and not empty(p.edges)) {
				float tps <- sum(list<route>(p.edges) collect each.temps_trafic);
				if (meilleur_tous < 0 or tps < meilleur_tous) { meilleur_tous <- tps; plus_rapide <- h; }
				if (not h.complet and (meilleur < 0 or tps < meilleur)) { meilleur <- tps; hopital_dest <- h; }
			}
		}
		if (hopital_dest = nil) { hopital_dest <- plus_rapide; }   // tous pleins : on va quand même au plus rapide
		redirige <- (hopital_dest != nil and plus_rapide != nil and hopital_dest != plus_rapide);
	}

	action arrivee {
		if (etat = "vers_accident") {
			arrivee_mission <- (time - heure_appel_mission) / 60.0;
			ask world { do enregistrer_arrivee(s: myself.service, d: myself.arrivee_mission); }
			mission.secours_sur_place <- true;
			etat <- "sur_place";
			fin_sur_place <- time + duree_sur_place;
			cible <- nil;
		} else if (etat = "vers_hopital") {
			ask hopital_dest { do admettre; }
			ask world {
				do enregistrer_patient(s: myself.service, hop: myself.hopital_dest.nom,
					arrivee: myself.arrivee_mission, total: (time - myself.heure_appel_mission) / 60.0);
			}
			patient_a_bord <- false;
			trace <- [];
			if (service = "SAMU") {
				base <- hopital_dest.acces;     // l'ambulance reste disponible à cet hôpital
				etat <- "disponible";
				cible <- nil;
			} else {
				etat <- "retour_base";          // les pompiers rentrent à la caserne
				cible <- base;
				recalcul <- true;
			}
		} else {
			etat <- "disponible";
			cible <- nil;
		}
	}

	// destination inaccessible : mission annulée
	action abandon {
		write service + " : destination inaccessible, mission annulée.";
		nb_echecs <- nb_echecs + 1;
		if (mission != nil) { ask mission { do die; } }
		mission <- nil;
		patient_a_bord <- false;
		trace <- [];
		location <- base;
		etat <- "disponible";
		cible <- nil;
		bloque <- 0;
	}

	aspect defaut {
		if (length(trace) > 1) {
			draw polyline(trace + [location]) color: patient_a_bord ? #deepskyblue : #tomato width: 3.0;
		}
		// rouge = vide, bleu = patient à bord
		rgb c <- patient_a_bord ? #blue : #red;
		if (en_mission) {
			draw circle(28.0) color: rgb(255, 255, 255, 40) border: (cycle mod 2 = 0) ? #blue : #red;   // gyrophare
		}
		// icônes PNG (dossier includes) : vide = rouge, patient à bord = bleu
		draw circle(26.0) color: patient_a_bord ? rgb(0, 80, 255, 120) : rgb(255, 0, 0, 120);
		draw ((service = "SAMU") ? icone_amb_vide : icone_pomp_vide) size: {50.0, 50.0};
	}
}

// =========================================================================
// EXPÉRIENCES
// =========================================================================

// Base commune (non lançable seule) : paramètres et affichages
experiment Base virtual: true type: gui {
	parameter "Fichier OSM" var: fichier_osm category: "Données";
	parameter "Multiplicateur de trafic" var: multiplicateur_trafic init: 1.0 min: 0.0 max: 5.0 category: "Circulation";
	parameter "Part de conducteurs avec GPS" var: part_gps init: 0.3 min: 0.0 max: 1.0 category: "Circulation";
	parameter "Part de « mamies » (ne se rangent pas)" var: part_mamies init: 0.1 min: 0.0 max: 1.0 category: "Circulation";
	parameter "Feux tricolores" var: avec_feux init: true category: "Circulation";
	parameter "Durée du feu vert (s)" var: duree_feu_vert init: 30.0 min: 5.0 max: 120.0 category: "Circulation";
	parameter "Ambulances par hôpital" var: ambulances_par_hopital init: 1 min: 0 max: 10 category: "Secours";
	parameter "Camions de pompiers" var: nb_pompiers init: 2 min: 0 max: 10 category: "Secours";
	parameter "Accidents par heure" var: accidents_par_heure init: 20.0 min: 1.0 max: 200.0 category: "Secours";
	parameter "Part d'accidents graves (pompiers)" var: part_accidents_pompiers init: 0.4 min: 0.0 max: 1.0 category: "Secours";
	parameter "Sensibilité des secours aux bouchons" var: sensibilite_secours init: 0.5 min: 0.0 max: 1.0 category: "Secours";
	parameter "Enregistrer les missions (CSV)" var: sauver_csv init: true category: "Secours";
	parameter "Lits par hôpital" var: lits_par_hopital init: 6 min: 1 max: 100 category: "Hôpitaux";
	parameter "Durée d'hospitalisation (min)" var: duree_sejour_min init: 60.0 min: 5.0 max: 600.0 category: "Hôpitaux";
	parameter "Lits déjà occupés au départ (part)" var: occupation_initiale init: 0.6 min: 0.0 max: 1.0 category: "Hôpitaux";
	parameter "Distance d'écoute de la sirène (m)" var: rayon_sirene init: 80.0 min: 20.0 max: 300.0 category: "Circulation";
	parameter "Afficher les feux bruts d'OSM (carrés blancs)" var: montrer_feux_osm init: true category: "Circulation";
	parameter "Piétons" var: nb_pietons init: 150 min: 0 max: 2000 category: "Bus, vélos, piétons";
	parameter "Vélos" var: nb_velos init: 80 min: 0 max: 1000 category: "Bus, vélos, piétons";
	parameter "Lignes de bus" var: nb_lignes_bus init: 3 min: 0 max: 6 category: "Bus, vélos, piétons";
	parameter "Bus par ligne" var: bus_par_ligne init: 2 min: 1 max: 6 category: "Bus, vélos, piétons";

	output {
		display "Ville" type: opengl background: rgb(20, 20, 30) {
			species batiment aspect: defaut refresh: false;
			species chemin aspect: defaut refresh: false;
			species route aspect: defaut;
			species ligne_bus aspect: defaut;
			species arret_bus aspect: defaut;
			species passage_pieton aspect: defaut;
			species feu aspect: defaut;
			graphics "zones" {
				loop c over: centres_bouchon {
					draw circle(rayon_bouchon) at: c color: rgb(255, 120, 0, 50) border: #orange;
					draw "EMBOUTEILLAGE" at: c color: #orange;
				}
				loop c over: centres_chantier {
					draw circle(rayon_chantier) at: c color: rgb(255, 0, 255, 50) border: #magenta;
					draw "TRAVAUX" at: c color: #magenta;
				}
				loop a over: arbres_tombes {
					draw circle(18.0) at: a color: rgb(30, 120, 30) border: #brown;
					draw "ARBRE" at: a + {20.0, 0.0} color: #lightgreen font: font("SansSerif", 14, #bold);
				}
				if (montrer_feux_osm) {
					loop p over: feux_osm { draw square(3.0) at: p color: #white; }
				}
			}
			species hopital aspect: defaut;
			species caserne aspect: defaut;
			species accident aspect: defaut;
			species pieton aspect: defaut;
			species velo aspect: defaut;
			species vehicule_secours aspect: defaut;
			species voiture aspect: defaut;      // au-dessus des secours : on voit les voitures qui se rangent
			species bus aspect: defaut;
			graphics "legende" {
				float x <- world.shape.width * 0.02;
				float y <- world.shape.height * 0.04;
				float h <- world.shape.height * 0.03;
				draw scenario + "  |  " + current_date.hour + "h" + ((current_date.minute < 10) ? "0" : "") + current_date.minute
					+ ((current_date.second < 10) ? ":0" : ":") + current_date.second at: {x, y} color: #white;
				draw "Secours : rouge = vide, bleu = patient à bord. Voitures vertes = se rangent, roses = « mamies »." at: {x, y + h} color: #white;
				draw "Routes : magenta = fermée (travaux ou arbre), bleu foncé = interdite aux voitures (OSM)." at: {x, y + 2 * h} color: #lightgray;
				draw "Bus = rectangles « BUS » (couleur de la ligne), arrêts = carrés bleus « B », vélos = triangles verts, piétons = ronds blancs." at: {x, y + 3 * h} color: #lightgray;
			}
		}

		// Caméra qui suit le véhicule de secours en mission.
		// Si votre version de GAMA refuse la ligne "camera", supprimez ce display entier.
		display "Suivi du véhicule de secours" type: opengl background: rgb(20, 20, 30) {
			camera "default" location: {point_suivi.x, point_suivi.y, 500.0} target: {point_suivi.x, point_suivi.y, 0.0} dynamic: true;
			species batiment aspect: defaut refresh: false;
			species route aspect: defaut;
			species feu aspect: defaut;
			species hopital aspect: defaut;
			species caserne aspect: defaut;
			species accident aspect: defaut;
			species pieton aspect: defaut;
			species velo aspect: defaut;
			species vehicule_secours aspect: defaut;
			species voiture aspect: defaut;      // au-dessus des secours : on voit les voitures qui se rangent
			species bus aspect: defaut;
		}

		display "Temps d'intervention" refresh: every(10 #cycles) {
			// noms courts dans la légende (pas sous les barres) + polices lisibles
			chart "Temps moyen (min)" type: histogram position: {0, 0} size: {1.0, 0.5}
				series_label_position: legend
				title_font: font("SansSerif", 16, #bold) tick_font: font("SansSerif", 12, #plain)
				label_font: font("SansSerif", 13, #plain) legend_font: font("SansSerif", 13, #plain) {
				data "SAMU sur place" value: empty(arrivee_samu) ? 0.0 : mean(arrivee_samu) color: #red;
				data "SAMU hôpital" value: empty(total_samu) ? 0.0 : mean(total_samu) color: #blue;
				data "Pomp. sur place" value: empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers) color: #orange;
				data "Pomp. hôpital" value: empty(total_pompiers) ? 0.0 : mean(total_pompiers) color: #darkblue;
			}
			chart "Temps moyen d'arrivée sur place (min)" type: series position: {0, 0.5} size: {1.0, 0.5}
				x_label: "cycles (1 cycle = 1 s)"
				title_font: font("SansSerif", 16, #bold) tick_font: font("SansSerif", 12, #plain)
				label_font: font("SansSerif", 13, #plain) legend_font: font("SansSerif", 13, #plain) {
				data "SAMU" value: empty(arrivee_samu) ? 0.0 : mean(arrivee_samu) color: #red;
				data "Pompiers" value: empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers) color: #orange;
			}
		}
		monitor "Scénario" value: scenario;
		monitor "Accidents" value: nb_accidents;
		monitor "Accidents en attente d'un véhicule" value: accident count (each.pris_par = nil);
		monitor "Patients arrivés à l'hôpital" value: nb_patients_hopital;
		monitor "SAMU : arrivée moyenne (min)" value: (empty(arrivee_samu) ? 0.0 : mean(arrivee_samu)) with_precision 2;
		monitor "Pompiers : arrivée moyenne (min)" value: (empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers)) with_precision 2;
		monitor "Temps moyen jusqu'à l'hôpital (min)" value: (empty(total_samu + total_pompiers) ? 0.0 : mean(total_samu + total_pompiers)) with_precision 2;
		monitor "Secondes perdues derrière une « mamie »" value: nb_gene_mamie;
		monitor "Voitures qui se rangent en ce moment" value: voiture count each.se_range;
		monitor "Feux : carrefours / piétons / ignorés" value: string(nb_feux_carrefour) + " / " + string(nb_feux_pietons) + " / " + string(nb_feux_ignores);
		monitor "Missions annulées" value: nb_echecs;
		monitor "Bus / vélos / piétons" value: string(length(bus)) + " / " + string(length(velo)) + " / " + string(length(pieton));
		monitor "Passages piétons occupés" value: passage_pieton count each.occupe;
		monitor "Patients redirigés (hôpital plein)" value: nb_redirections;
		monitor "Lits occupés / total" value: string(sum(hopital collect length(each.sorties))) + " / " + string(sum(hopital collect each.lits));
		monitor "Routes en travaux dans OSM" value: nb_routes_osm_travaux;
		monitor "Routes interdites aux voitures (OSM)" value: nb_routes_interdites;
	}
}

// ---------- Un scénario par expérience ----------
// Vitesse : réglez-la avec le curseur de GAMA (aucune limite dans le code).
experiment Scenario_1_Sans_Circulation parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Sans circulation" read_only: true category: "Scénario";
}

experiment Scenario_2_Circulation_Normale parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Circulation normale" read_only: true category: "Scénario";
}

experiment Scenario_3_Embouteillage parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Embouteillage" read_only: true category: "Scénario";
	parameter "Zones d'embouteillage" var: nb_zones_bouchon init: 3 min: 1 max: 10 category: "Scénario";
}

experiment Scenario_4_Travaux parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Travaux" read_only: true category: "Scénario";
	parameter "Nombre de chantiers" var: nb_chantiers init: 2 min: 1 max: 10 category: "Scénario";
	parameter "Rayon d'un chantier (m)" var: rayon_chantier init: 100.0 min: 20.0 max: 500.0 category: "Scénario";
}

experiment Scenario_5_Tempete parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Tempête" read_only: true category: "Scénario";
	parameter "Facteur de vitesse (tempête)" var: facteur_tempete init: 0.6 min: 0.2 max: 1.0 category: "Scénario";
	parameter "Accidents multipliés par" var: multiplicateur_accidents_tempete init: 2.0 min: 1.0 max: 5.0 category: "Scénario";
	parameter "Arbres tombés sur la route" var: nb_arbres init: 8 min: 0 max: 50 category: "Scénario";
}
