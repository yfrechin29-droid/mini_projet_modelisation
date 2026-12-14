/**
* Name: reseau
* Description: Secours en ville sur un réseau routier OpenStreetMap.
*   Des accidents apparaissent au hasard. Une ambulance (SAMU) part d'un hôpital, va sur le lieu
*   de l'accident, prend le patient en charge et l'emmène à l'hôpital le plus rapide à rejoindre.
*   Les pompiers partent de la caserne, vont sur l'accident, emmènent la victime à l'hôpital puis
*   rentrent à la caserne. Véhicule vide = rouge, véhicule avec un patient = bleu.
*
*   Un hélicoptère du SAMU, basé à l'hôpital principal, vole en ligne droite vers les accidents
*   éloignés ou vitaux.
*   Agents : route, intersection, feu, batiment, hopital, caserne, accident, voiture, vehicule_secours, helicoptere.
*   Interactions locales :
*     - chaque route calcule sa vitesse à partir des véhicules qui roulent dessus ;
*     - les feux tricolores (réels, issus d'OSM) arrêtent les voitures ; les secours passent au rouge en ralentissant ;
*     - une voiture qui entend une sirène à moins de 40 m se range sur le côté,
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
		            "unclassified", "residential", "living_street", "construction", "traffic_signals"],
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
		"Embouteillage"::1200, "Travaux"::500];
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
	int nb_helicos <- 1;                  // hélicoptères du SAMU (basés à l'hôpital principal)
	float vitesse_helico_kmh <- 200.0;    // km/h, en ligne droite (ignore routes et bouchons)
	float seuil_helico <- 800.0;          // m : accident à plus de cette distance de tout hôpital -> hélico
	float part_vitale <- 0.1;             // part d'urgences vitales confiées à l'hélico
	float duree_sur_place_helico <- 3.0 #mn;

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
	float distance_max_feu <- 30.0;      // m : un feu OSM est rattaché au carrefour le plus proche
	list<point> centres_bouchon <- [];
	list<point> centres_chantier <- [];

	// accidents tirés à l'avance : identiques dans tous les scénarios
	list<float> acc_heures <- [];
	list<point> acc_lieux <- [];
	list<string> acc_types <- [];
	list<bool> acc_vital <- [];           // urgence vitale (hélicoptère)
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
	hopital hopital_principal;            // hélistation
	list<float> arrivee_helico <- [];
	list<float> total_helico <- [];
	int nb_missions_helico <- 0;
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
			}
			if (amenity_str = "hospital") {
				create hopital { shape <- geom; nom <- string(geom get ("name")); }
			} else if (amenity_str = "fire_station" or building_str = "fire_station") {
				// caserne réelle : point, contour ou bâtiment marqué amenity=fire_station ou building=fire_station
				create caserne { shape <- geom; nom <- string(geom get ("name")); }
			}
			if (building_str != nil and length(geom.points) > 2) {
				create batiment { shape <- (geom.area > 0) ? geom : polygon(geom.points); }
			} else if (highway_str != nil and length(geom.points) > 1) {
				string ms <- string(geom get ("maxspeed"));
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
					interdit_voitures <- (acces_str in ["no", "private"]) or (motor_str in ["no", "private"]);
					sens <- string(geom get ("oneway"));
					jonction <- string(geom get ("junction"));
					float vd <- (categorie in vitesse_par_type.keys) ? vitesse_par_type[categorie] : 30.0;
					vmax_kmh <- (ms != nil and is_number(ms)) ? float(ms) : vd;
					voies <- (ln != nil and is_number(ln)) ? max(1, int(ln)) : 1;
				}
			}
		}
		write "Tronçons OSM : " + length(troncon_osm) + ", bâtiments : " + length(batiment)
			+ ", hôpitaux : " + length(hopital) + ", casernes : " + length(caserne) + ", feux OSM : " + length(feux_osm);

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
					do initialiser;
				}
			}
		}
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
		ask hopital {
			if (not dead(self)) {
				ask (hopital where (each != self and (each.location distance_to self.location) < 200.0)) { do die; }
			}
		}
		ask hopital {
			if (nom = nil or nom = "" or nom = "nil") { nom <- "Hôpital"; }
			acces <- (intersection closest_to self).location;
		}
		// même chose pour les casernes (bâtiment + point "amenity" du même site)
		ask caserne {
			if (not dead(self)) {
				ask (caserne where (each != self and (each.location distance_to self.location) < 200.0)) { do die; }
			}
		}
		if (empty(caserne)) {
			write "ATTENTION : aucune caserne dans le fichier OSM (amenity=fire_station). Agrandissez la zone exportée "
				+ "pour inclure la vraie caserne. En attendant, une caserne fictive est placée.";
			create caserne {
				point p <- {world.shape.width * 0.25, world.shape.height * 0.75};
				shape <- circle(30.0) at_location ((intersection closest_to p).location);
				nom <- "Caserne fictive";
			}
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
			add flip(part_vitale) to: acc_vital;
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
		ask intersection { ouverte <- not empty(entrantes where (not each.fermee)); }

		// --- 5.8 Feux tricolores RÉELS (OSM) : chaque feu est rattaché au carrefour le plus proche.
		//         Plusieurs feux OSM d'un même carrefour (un par voie d'arrivée) donnent un seul feu.
		if (avec_feux) {
			list<intersection> carrefours_feux <- [];
			loop p over: feux_osm {
				intersection n <- intersection closest_to p;
				if (n != nil and (n distance_to p) <= distance_max_feu and not (n in carrefours_feux)) {
					add n to: carrefours_feux;
				}
			}
			if (empty(carrefours_feux)) {
				write "ATTENTION : aucun feu tricolore (highway=traffic_signals) dans le fichier OSM : pas de feux.";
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
			write "Feux tricolores : " + length(feux_osm) + " feux dans OSM -> " + length(feu) + " carrefours équipés";
		}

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
		// hélicoptère(s) du SAMU : hélistation sur l'hôpital le plus central
		hopital_principal <- hopital closest_to world.location;
		create helicoptere number: nb_helicos {
			base <- hopital_principal.location;
			location <- base;
		}
		write "Hélicoptères : " + nb_helicos + " à " + hopital_principal.nom;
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
	}

	reflex nouvel_accident when: prochain_accident < length(acc_heures) and time >= acc_heures[prochain_accident] {
		point p <- acc_lieux[prochain_accident];
		intersection n <- intersection closest_to p;
		if (not n.ouverte) { n <- (intersection where each.ouverte) closest_to p; }
		string s <- acc_types[prochain_accident];
		if (s = "pompiers" and nb_pompiers = 0) { s <- "SAMU"; }
		if (s = "SAMU" and (vehicule_secours count (each.service = "SAMU")) = 0) { s <- "pompiers"; }
		// accident loin de tout hôpital ou urgence vitale : on envoie l'hélicoptère
		if (nb_helicos > 0) {
			float d_hop <- min(hopital collect (each.location distance_to n.location));
			if (acc_vital[prochain_accident] or d_hop > seuil_helico) { s <- "helico"; }
		}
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
		if (s = "SAMU") { add d to: arrivee_samu; } else if (s = "helico") { add d to: arrivee_helico; } else { add d to: arrivee_pompiers; }
	}

	action enregistrer_patient (string s, string hop, float arrivee, float total) {
		if (s = "SAMU") { add total to: total_samu; } else if (s = "helico") { add total to: total_helico; } else { add total to: total_pompiers; }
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
	int groupe <- 0;              // groupe de feu (0 ou 1)
	bool fermee <- false;         // travaux
	bool en_travaux_osm <- false; // highway=construction dans OSM
	bool interdit_voitures <- false; // access=no / motor_vehicle=no dans OSM
	bool en_bouchon <- false;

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
		if (fermee) { c <- #magenta; }
		draw shape color: c width: fermee ? 4.0 : ((categorie in grands_axes) ? 2.5 : 1.2);
	}
}

species intersection {
	list<route> entrantes <- [];
	bool ouverte <- true;
}

species feu {
	float decalage <- 0.0;
	int phase <- 0;    // groupe qui a le vert : 0 (est-ouest) ou 1 (nord-sud)

	reflex changer {
		phase <- int((time + decalage) / duree_feu_vert) mod 2;
	}

	aspect defaut {
		draw circle(5.0) at: location + {-4.0, 0.0} color: (phase = 0) ? #lime : #red border: #black;
		draw circle(5.0) at: location + {4.0, 0.0} color: (phase = 1) ? #lime : #red border: #black;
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
	string service_demande;   // "SAMU", "pompiers" ou "helico"
	float heure_appel;
	agent pris_par;           // véhicule de secours ou hélicoptère
	bool secours_sur_place <- false;

	aspect defaut {
		rgb c <- (service_demande = "pompiers") ? #orange : ((service_demande = "helico") ? #cyan : #yellow);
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

	// vitesse décidée localement, à partir de la seule route où se trouve l'agent
	action calculer_vitesse {
		float v <- vitesse_max;
		if (current_edge != nil) {
			route r <- route(current_edge);
			float limite <- prioritaire ? r.vmax * 1.3 : r.vmax;   // les secours peuvent dépasser la limite
			v <- min(v, limite) * (1.0 - sensibilite * (1.0 - r.facteur_vitesse));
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
		// interaction locale : sirène à moins de 40 m -> on se range (sauf les "mamies")
		se_range <- false;
		if (not empty((vehicule_secours at_distance 40.0) where each.en_mission)) {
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
		// une voiture qui se range est dessinée décalée sur le côté droit
		point decal <- se_range ? {cos(heading + 90) * 6.0, sin(heading + 90) * 6.0} : {0.0, 0.0};
		rgb c <- mamie ? #pink : ((strategie = "GPS") ? #yellow : rgb(255, 240, 200));
		draw rectangle(8.0, 4.0) at: location + decal rotate: heading color: c;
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

species helicoptere skills: [moving] {
	string etat <- "disponible";     // disponible, vers_accident, sur_place, vers_hopital, retour_base
	bool en_mission <- false update: etat in ["vers_accident", "vers_hopital"];
	bool patient_a_bord <- false;
	point base;                      // hélistation
	point cible;
	accident mission;
	hopital hopital_dest;
	float heure_appel_mission <- 0.0;
	float arrivee_mission <- 0.0;
	float fin_sur_place <- 0.0;
	image_file icone_helico <- image_file("../includes/helicoptere.png");

	// prend l'urgence "hélico" en attente la plus proche (aussi en rentrant à la base)
	reflex choisir_mission when: etat in ["disponible", "retour_base"] {
		list<accident> libres <- accident where (each.pris_par = nil and each.service_demande = "helico");
		if (not empty(libres)) {
			mission <- libres closest_to self;
			mission.pris_par <- self;
			heure_appel_mission <- mission.heure_appel;
			etat <- "vers_accident";
			cible <- mission.location;
		}
	}

	// vol en ligne droite : pas de graphe, pas de bouchons, pas de feux
	reflex voler when: etat in ["vers_accident", "vers_hopital", "retour_base"] {
		// l'hôpital visé est devenu plein pendant le vol : on va au suivant
		if (etat = "vers_hopital" and hopital_dest.complet) {
			hopital ancien <- hopital_dest;
			do choisir_hopital;
			if (hopital_dest != ancien) {
				nb_redirections <- nb_redirections + 1;
				write "Hélico : " + ancien.nom + " est plein pendant le vol, direction " + hopital_dest.nom;
				cible <- hopital_dest.location;
			}
		}
		float v <- vitesse_helico_kmh / 3.6;
		if ((location distance_to cible) <= v * step) {
			location <- cible;
			do arrivee;
		} else {
			do goto target: cible speed: v;
		}
	}

	reflex prise_en_charge when: etat = "sur_place" and time >= fin_sur_place {
		ask mission { do die; }
		mission <- nil;
		patient_a_bord <- true;
		hopital plus_proche <- hopital closest_to self;
		do choisir_hopital;
		if (hopital_dest != plus_proche) {
			nb_redirections <- nb_redirections + 1;
			write "Hélico : " + plus_proche.nom + " est plein, direction " + hopital_dest.nom;
		}
		etat <- "vers_hopital";
		cible <- hopital_dest.location;
	}

	// en vol, l'hôpital le plus rapide est le plus proche : on prend le plus proche qui a un lit libre
	action choisir_hopital {
		list<hopital> libres <- hopital where (not each.complet);
		hopital_dest <- empty(libres) ? (hopital closest_to self) : (libres closest_to self);
	}

	action arrivee {
		if (etat = "vers_accident") {
			arrivee_mission <- (time - heure_appel_mission) / 60.0;
			ask world { do enregistrer_arrivee(s: "helico", d: myself.arrivee_mission); }
			mission.secours_sur_place <- true;
			etat <- "sur_place";
			fin_sur_place <- time + duree_sur_place_helico;
		} else if (etat = "vers_hopital") {
			ask hopital_dest { do admettre; }
			ask world {
				do enregistrer_patient(s: "helico", hop: myself.hopital_dest.nom,
					arrivee: myself.arrivee_mission, total: (time - myself.heure_appel_mission) / 60.0);
			}
			nb_missions_helico <- nb_missions_helico + 1;
			patient_a_bord <- false;
			etat <- "retour_base";
			cible <- base;
		} else {
			etat <- "disponible";
		}
	}

	aspect defaut {
		// hélistation
		draw circle(22.0) at: base color: rgb(40, 40, 40) border: #white;
		draw "H" at: base + {-6.0, 8.0} color: #white font: font("SansSerif", 20, #bold);
		// trajectoire prévue (ligne droite)
		if (cible != nil and etat in ["vers_accident", "vers_hopital", "retour_base"]) {
			draw line([location, cible]) color: patient_a_bord ? #deepskyblue : #tomato width: 2.0;
		}
		// rouge = vide, bleu = patient à bord
		draw circle(30.0) color: patient_a_bord ? rgb(0, 80, 255, 120) : rgb(255, 0, 0, 120);
		draw icone_helico size: {60.0, 60.0};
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
	parameter "Hélicoptères du SAMU" var: nb_helicos init: 1 min: 0 max: 5 category: "Hélicoptère";
	parameter "Vitesse de l'hélicoptère (km/h)" var: vitesse_helico_kmh init: 200.0 min: 80.0 max: 300.0 category: "Hélicoptère";
	parameter "Distance à un hôpital pour envoyer l'hélico (m)" var: seuil_helico init: 800.0 min: 100.0 max: 10000.0 category: "Hélicoptère";
	parameter "Part d'urgences vitales (hélico)" var: part_vitale init: 0.1 min: 0.0 max: 1.0 category: "Hélicoptère";

	output {
		display "Ville" type: opengl background: rgb(20, 20, 30) {
			species batiment aspect: defaut refresh: false;
			species route aspect: defaut;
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
			}
			species hopital aspect: defaut;
			species caserne aspect: defaut;
			species accident aspect: defaut;
			species voiture aspect: defaut;
			species vehicule_secours aspect: defaut;
			species helicoptere aspect: defaut;
			graphics "legende" {
				float x <- world.shape.width * 0.02;
				float y <- world.shape.height * 0.04;
				float h <- world.shape.height * 0.03;
				draw scenario + "  |  " + current_date.hour + "h" + ((current_date.minute < 10) ? "0" : "") + current_date.minute
					+ ((current_date.second < 10) ? ":0" : ":") + current_date.second at: {x, y} color: #white;
				draw "Secours : rouge = vide, bleu = patient à bord. Hélico : accidents cyan. Voitures roses = « mamies »." at: {x, y + h} color: #white;
				draw "Routes : magenta = fermée (travaux), bleu foncé = interdite aux voitures (OSM)." at: {x, y + 2 * h} color: #lightgray;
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
			species voiture aspect: defaut;
			species vehicule_secours aspect: defaut;
			species helicoptere aspect: defaut;
		}

		display "Temps d'intervention" refresh: every(10 #cycles) {
			chart "Temps moyen (min)" type: histogram position: {0, 0} size: {1.0, 0.5} {
				data "SAMU : arrivée sur place" value: empty(arrivee_samu) ? 0.0 : mean(arrivee_samu) color: #red;
				data "SAMU : patient à l'hôpital" value: empty(total_samu) ? 0.0 : mean(total_samu) color: #blue;
				data "Pompiers : arrivée sur place" value: empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers) color: #orange;
				data "Pompiers : patient à l'hôpital" value: empty(total_pompiers) ? 0.0 : mean(total_pompiers) color: #darkblue;
				data "Hélico : arrivée sur place" value: empty(arrivee_helico) ? 0.0 : mean(arrivee_helico) color: #cyan;
				data "Hélico : patient à l'hôpital" value: empty(total_helico) ? 0.0 : mean(total_helico) color: #teal;
			}
			chart "Évolution du temps moyen d'arrivée sur place (min)" type: series position: {0, 0.5} size: {1.0, 0.5} {
				data "SAMU" value: empty(arrivee_samu) ? 0.0 : mean(arrivee_samu) color: #red;
				data "Pompiers" value: empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers) color: #orange;
				data "Hélico" value: empty(arrivee_helico) ? 0.0 : mean(arrivee_helico) color: #cyan;
			}
		}
		monitor "Scénario" value: scenario;
		monitor "Accidents" value: nb_accidents;
		monitor "Accidents en attente d'un véhicule" value: accident count (each.pris_par = nil);
		monitor "Patients arrivés à l'hôpital" value: nb_patients_hopital;
		monitor "SAMU : arrivée moyenne (min)" value: (empty(arrivee_samu) ? 0.0 : mean(arrivee_samu)) with_precision 2;
		monitor "Pompiers : arrivée moyenne (min)" value: (empty(arrivee_pompiers) ? 0.0 : mean(arrivee_pompiers)) with_precision 2;
		monitor "Temps moyen jusqu'à l'hôpital (min)" value: (empty(total_samu + total_pompiers + total_helico) ? 0.0 : mean(total_samu + total_pompiers + total_helico)) with_precision 2;
		monitor "Secondes perdues derrière une « mamie »" value: nb_gene_mamie;
		monitor "Missions annulées" value: nb_echecs;
		monitor "Patients redirigés (hôpital plein)" value: nb_redirections;
		monitor "Missions hélicoptère terminées" value: nb_missions_helico;
		monitor "Hélico : arrivée moyenne (min)" value: (empty(arrivee_helico) ? 0.0 : mean(arrivee_helico)) with_precision 2;
		monitor "Hélico : patient à l'hôpital (min)" value: (empty(total_helico) ? 0.0 : mean(total_helico)) with_precision 2;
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
