/**
* Name: SecoursHopitauxOSM
* Description: Accès à l'hôpital en ville, sur un réseau routier OpenStreetMap.
*   L'ambulance part TOUJOURS du même endroit (le point du réseau le plus éloigné de l'hôpital)
*   et suit TOUJOURS le même itinéraire (le plus rapide sans circulation). Seule la circulation
*   change d'un scénario à l'autre, ce qui permet de comparer les temps d'intervention :
*   sans circulation, circulation normale.
*
*   Agents : route, intersection, batiment, hopital, voiture, ambulance.
*   Interactions locales :
*     - chaque route calcule sa vitesse à partir des véhicules qui roulent dessus ;
*     - chaque véhicule règle sa vitesse sur la route où il se trouve ;
*     - les voitures proches d'une ambulance ralentissent et se rangent.
*   Stratégies individuelles :
*     - ambulance : "itinéraire fixe" (toujours le même) ou "GPS adaptatif" (recalcule avec le trafic) ;
*     - voitures : "habitude" (chemin le plus court à vide) ou "GPS" (chemin avec le trafic).
* Tags: osm, gis, traffic, emergency, hospital
*/

model SecoursHopitauxOSM

global {

	// =====================================================================
	// 1. DONNÉES OSM
	// =====================================================================
	string fichier_osm <- "../includes/map.osm";

	map filtrage <- map([
		"highway"::["motorway", "motorway_link", "trunk", "trunk_link", "primary", "primary_link",
		            "secondary", "secondary_link", "tertiary", "tertiary_link",
		            "unclassified", "residential", "living_street"],
		"building"::["yes", "house", "residential", "apartments", "detached", "semidetached_house", "terrace",
		             "commercial", "retail", "office", "industrial", "warehouse", "school", "university",
		             "college", "hospital", "public", "civic", "church", "hotel", "garage"],
		"amenity"::["hospital"]
	]);

	file<geometry> osmfile <- file<geometry>(osm_file(fichier_osm, filtrage));
	geometry shape <- envelope(osmfile);

	map<string, float> vitesse_par_type <- ["motorway"::110.0, "trunk"::90.0, "primary"::50.0,
		"secondary"::50.0, "tertiary"::50.0, "unclassified"::40.0, "residential"::30.0, "living_street"::20.0];
	list<string> grands_axes <- ["motorway", "trunk", "primary", "secondary", "tertiary"];

	// =====================================================================
	// 2. TEMPS ET HASARD (graine fixe : mêmes voitures à chaque lancement)
	// =====================================================================
	float seed <- 42.0;
	float step <- 1.0 #s;
	date starting_date <- date([2025, 3, 10, 8, 0, 0]);

	// =====================================================================
	// 3. PARAMÈTRES
	// =====================================================================
	string scenario <- "Circulation normale";
	map<string, int> voitures_par_scenario <- ["Sans circulation"::0, "Circulation normale"::400];
	float multiplicateur_trafic <- 1.0;    // adapte le nombre de voitures à la taille de la zone
	float part_vers_itineraire <- 0.5;     // part des trajets de voitures qui croisent l'itinéraire
	float part_gps <- 0.3;                 // part des conducteurs qui suivent un GPS
	string strategie_ambulance <- "itinéraire fixe";   // "itinéraire fixe" ou "GPS adaptatif"
	float sensibilite_ambulance <- 0.6;    // 0 = ignore les bouchons, 1 = les subit comme une voiture
	float delai_entre_missions <- 60.0 #s;
	bool sauver_csv <- true;

	// =====================================================================
	// 4. RÉSEAU ET INDICATEURS
	// =====================================================================
	graph g_complet;   // toutes les routes (sert à fixer le départ et l'itinéraire de référence)
	graph g_libre;     // routes ouvertes, temps de parcours à vide
	graph g_trafic;    // routes ouvertes, temps de parcours avec le trafic du moment
	list<route> routes_ouvertes <- [];

	hopital hopital_cible;
	point point_depart;
	path itineraire_reference;     // itinéraire suivi (le même dans tous les scénarios)
	list<point> points_itineraire <- [];
	float temps_reference <- 0.0;  // min, itinéraire de référence sans aucune voiture
	float longueur_itineraire <- 0.0;

	list<float> temps_interventions <- [];   // minutes, du départ à l'arrivée à l'hôpital
	float dernier_temps <- 0.0;
	int nb_missions <- 0;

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

			if (amenity_str = "hospital") {
				create hopital {
					shape <- geom;
					nom <- string(geom get ("name"));
				}
			}
			if (building_str != nil and length(geom.points) > 2) {
				create batiment { shape <- (geom.area > 0) ? geom : polygon(geom.points); }
			} else if (highway_str != nil and length(geom.points) > 1) {
				string ms <- string(geom get ("maxspeed"));
				string ln <- string(geom get ("lanes"));
				create troncon_osm {
					shape <- (geom.area > 0) ? polyline(geom.points) : geom;
					categorie <- replace(highway_str, "_link", "");
					sens <- string(geom get ("oneway"));
					jonction <- string(geom get ("junction"));
					float vd <- (categorie in vitesse_par_type.keys) ? vitesse_par_type[categorie] : 30.0;
					vmax_kmh <- (ms != nil and is_number(ms)) ? float(ms) : vd;
					voies <- (ln != nil and is_number(ln)) ? max(1, int(ln)) : 1;
				}
			}
		}
		write "Tronçons OSM : " + length(troncon_osm) + ", bâtiments : " + length(batiment) + ", hôpitaux : " + length(hopital);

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
				do initialiser;
			}
			if (not sens_unique) {
				create route {
					shape <- polyline(reverse(pts));
					categorie <- origine.categorie;
					vmax <- origine.vmax_kmh / 3.6;
					voies <- origine.voies;
					do initialiser;
				}
			}
		}
		ask troncon_osm { do die; }
		write "Routes : " + length(route);

		// --- 5.3 Graphe complet et intersections
		g_complet <- directed(as_edge_graph(route)) with_weights (route as_map (each::each.temps_libre));
		loop v over: g_complet.vertices {
			create intersection { location <- point(v); }
		}

		// --- 5.4 Hôpital cible : le plus proche du centre de la zone (fictif si aucun)
		if (empty(hopital)) {
			write "ATTENTION : aucun hôpital dans la zone OSM, un hôpital fictif est placé au centre.";
			create hopital {
				shape <- circle(40.0) at_location ((intersection closest_to world.location).location);
				nom <- "Hôpital fictif";
			}
		}
		ask hopital {
			if (nom = nil or nom = "" or nom = "nil") { nom <- "Hôpital"; }
			acces <- (intersection closest_to self).location;
		}
		hopital_cible <- hopital closest_to world.location;
		write "Hôpital cible : " + hopital_cible.nom;

		// --- 5.5 Point de départ FIXE : l'intersection la plus éloignée de l'hôpital
		//         d'où l'on peut rejoindre l'hôpital (identique dans tous les scénarios)
		list<intersection> candidats <- intersection sort_by (- (each distance_to hopital_cible.acces));
		loop c over: candidats {
			if (itineraire_reference = nil) {
				path p <- path_between(g_complet, c.location, hopital_cible.acces);
				if (p != nil and not empty(p.edges)) {
					point_depart <- c.location;
					itineraire_reference <- p;
				}
			}
		}
		temps_reference <- sum(list<route>(itineraire_reference.edges) collect each.temps_libre) / 60.0;
		longueur_itineraire <- sum(list<route>(itineraire_reference.edges) collect each.longueur);
		write "Départ fixe à " + int(point_depart distance_to hopital_cible.acces) + " m à vol d'oiseau de l'hôpital ; itinéraire de "
			+ int(longueur_itineraire) + " m, " + (temps_reference with_precision 1) + " min sans circulation";

		// --- 5.6 Graphes utilisés par les véhicules
		routes_ouvertes <- list(route);
		g_libre <- directed(as_edge_graph(routes_ouvertes)) with_weights (routes_ouvertes as_map (each::each.temps_libre));
		g_trafic <- directed(as_edge_graph(routes_ouvertes)) with_weights (routes_ouvertes as_map (each::each.temps_trafic));
		points_itineraire <- list<point>(itineraire_reference.vertices);

		// --- 5.7 Circulation de fond
		int nb_voitures <- int(voitures_par_scenario[scenario] * multiplicateur_trafic);
		create voiture number: nb_voitures;
		write "Voitures : " + nb_voitures;

		// --- 5.8 Ambulance
		create ambulance {
			location <- point_depart;
			prochaine_mission <- 30.0;   // laisse 30 s à la circulation pour s'installer
		}
	}

	// =====================================================================
	// 6. DYNAMIQUE GLOBALE
	// =====================================================================
	reflex mise_a_jour_routes {
		ask routes_ouvertes { do mettre_a_jour; }
	}

	// le GPS voit le trafic toutes les 30 s
	reflex mise_a_jour_gps when: every(30 #cycles) {
		g_trafic <- g_trafic with_weights (routes_ouvertes as_map (each::each.temps_trafic));
	}

	action enregistrer_mission (float duree, float distance) {
		add duree to: temps_interventions;
		dernier_temps <- duree;
		nb_missions <- nb_missions + 1;
		write "Mission " + nb_missions + " : " + (duree with_precision 2) + " min (référence sans circulation : "
			+ (temps_reference with_precision 2) + " min, retard : " + ((duree - temps_reference) with_precision 2) + " min)";
		if (sauver_csv) {
			save [scenario, nb_missions, duree, temps_reference, duree - temps_reference, distance, strategie_ambulance]
				to: "../results/missions_ambulances.csv" format: "csv" rewrite: false;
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

	action initialiser {
		longueur <- max(1.0, shape.perimeter);
		capacite <- max(1.0, voies * longueur / 12.0);   // ~ 1 véhicule tous les 12 m par voie
		temps_libre <- longueur / vmax;
		temps_trafic <- temps_libre;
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
		// gris = vide, vert = fluide, jaune = ralenti, rouge = bloqué
		float r <- min(1.0, (1.0 - facteur_vitesse) * 2.0);
		rgb c <- (charge_prec = 0) ? rgb(90, 90, 90) : rgb(int(255 * min(1.0, 2 * r)), int(255 * min(1.0, 2 - 2 * r)), 0);
		draw shape color: c width: (categorie in grands_axes) ? 2.5 : 1.2;
	}
}

species intersection { }

species batiment {
	aspect defaut {
		draw shape color: rgb(55, 55, 65);
	}
}

species hopital {
	string nom;
	point acces;
	int nb_patients <- 0;

	aspect defaut {
		float t <- (self = hopital_cible) ? 45.0 : 25.0;
		draw circle(t) at: location color: #white border: #red;
		draw rectangle(t * 1.2, t * 0.35) at: location color: #red;
		draw rectangle(t * 0.35, t * 1.2) at: location color: #red;
		draw nom + " (" + nb_patients + " patients)" at: location + {t + 5.0, -t / 2} color: #white;
	}
}

// =========================================================================
// AGENTS MOBILES
// =========================================================================

species vehicule skills: [moving] {
	float vitesse_max <- 50 / 3.6;   // m/s
	float sensibilite <- 1.0;        // 1 = subit toute la congestion, 0 = aucune
	point cible;
	bool recalcul <- true;
	int bloque <- 0;
	float vitesse_voulue <- 0.0;     // calculée par calculer_vitesse
	float dernier_pas <- 0.0;        // distance parcourue au dernier appel de avancer

	// vitesse décidée localement, à partir de la seule route où se trouve l'agent
	action calculer_vitesse {
		float v <- vitesse_max;
		if (current_edge != nil) {
			route r <- route(current_edge);
			v <- min(v, r.vmax) * (1.0 - sensibilite * (1.0 - r.facteur_vitesse));
		}
		vitesse_voulue <- max(0.5, v);
	}

	// avance vers la cible et se déclare sur la route empruntée
	action avancer (graph reseau) {
		point avant <- location;
		do goto target: cible on: reseau speed: vitesse_voulue recompute_path: recalcul;
		recalcul <- false;
		if (current_edge != nil) {
			route r <- route(current_edge);
			r.charge <- r.charge + 1.0;
		}
		dernier_pas <- avant distance_to location;
	}
}

species voiture parent: vehicule {
	string strategie;     // "habitude" ou "GPS"
	float depart <- 0.0;

	init {
		strategie <- flip(part_gps) ? "GPS" : "habitude";
		vitesse_max <- rnd(40.0, 55.0) / 3.6;
		location <- one_of(intersection).location;
		depart <- rnd(0.0, 60.0);
	}

	// une partie des voitures traverse l'itinéraire de l'ambulance (axe fréquenté)
	reflex choisir_destination when: cible = nil and time >= depart {
		cible <- (flip(part_vers_itineraire) and not empty(points_itineraire))
			? one_of(points_itineraire) : one_of(intersection).location;
		recalcul <- true;
	}

	reflex rouler when: cible != nil {
		do calculer_vitesse;
		// interaction locale : une ambulance en mission à moins de 50 m -> on se range
		if (not empty((ambulance at_distance 50.0) where each.en_mission)) { vitesse_voulue <- vitesse_voulue * 0.2; }
		if (strategie = "GPS" and (cycle mod 60 = 0)) { recalcul <- true; }
		do avancer(reseau: (strategie = "GPS") ? g_trafic : g_libre);
		if ((location distance_to cible) < 1.0) {
			cible <- nil;
			depart <- time + rnd(5.0, 60.0);
		} else if (dernier_pas < 0.01) {
			bloque <- bloque + 1;
			if (bloque > 30) {   // destination inaccessible (sens uniques)
				location <- one_of(intersection).location;
				cible <- nil;
				bloque <- 0;
			}
		} else {
			bloque <- 0;
		}
	}

	aspect defaut {
		draw rectangle(8.0, 4.0) rotate: heading color: (strategie = "GPS") ? #yellow : rgb(255, 240, 200);
	}
}

species ambulance parent: vehicule {
	string etat <- "attente";        // attente, mission
	bool en_mission <- false update: etat = "mission";
	float debut_mission <- 0.0;
	float distance_mission <- 0.0;
	float prochaine_mission <- 0.0;
	list<point> trace <- [];

	init {
		vitesse_max <- 70 / 3.6;
		sensibilite <- sensibilite_ambulance;
	}

	// chaque mission part du même point et vise le même hôpital
	reflex partir when: etat = "attente" and time >= prochaine_mission {
		location <- point_depart;
		cible <- hopital_cible.acces;
		recalcul <- true;
		etat <- "mission";
		debut_mission <- time;
		distance_mission <- 0.0;
		trace <- [location];
		bloque <- 0;
	}

	reflex rouler when: etat = "mission" {
		// "itinéraire fixe" : chemin le plus rapide à vide, jamais recalculé
		// "GPS adaptatif" : recalcule avec le trafic toutes les 30 s
		if (strategie_ambulance = "GPS adaptatif" and (cycle mod 30 = 0)) { recalcul <- true; }
		do calculer_vitesse;
		do avancer(reseau: (strategie_ambulance = "GPS adaptatif") ? g_trafic : g_libre);
		distance_mission <- distance_mission + dernier_pas;
		if (cycle mod 3 = 0) { add location to: trace; }
		if ((location distance_to cible) < 1.0) {
			hopital_cible.nb_patients <- hopital_cible.nb_patients + 1;
			ask world { do enregistrer_mission(duree: (time - myself.debut_mission) / 60.0, distance: myself.distance_mission); }
			etat <- "attente";
			cible <- nil;
			prochaine_mission <- time + delai_entre_missions;
		} else if (dernier_pas < 0.01) {
			bloque <- bloque + 1;
			if (bloque > 60) {
				write "Ambulance bloquée : mission annulée.";
				etat <- "attente";
				cible <- nil;
				prochaine_mission <- time + delai_entre_missions;
			}
		} else {
			bloque <- 0;
		}
	}

	aspect defaut {
		if (length(trace) > 1) {
			draw polyline(trace + [location]) color: #white width: 4.0;   // chemin déjà parcouru
		}
		bool clignote <- en_mission and (cycle mod 2 = 0);
		draw circle(30.0) color: rgb(0, 120, 255, 60) border: #white;     // halo pour la repérer
		draw circle(16.0) color: clignote ? #blue : #white border: #red;
		draw rectangle(20.0, 6.0) color: #red;
		draw rectangle(6.0, 20.0) color: #red;
		if (en_mission) {
			draw "AMBULANCE " + int((time - debut_mission) / 60) + " min " + (int(time - debut_mission) mod 60) + " s"
				at: location + {35.0, 0.0} color: #white;
		}
	}
}

// =========================================================================
// EXPÉRIENCES
// =========================================================================

// Base commune (non lançable seule) : paramètres et affichages
experiment Base virtual: true type: gui {
	parameter "Fichier OSM" var: fichier_osm category: "Données";
	parameter "Multiplicateur de trafic" var: multiplicateur_trafic init: 1.0 min: 0.0 max: 5.0 category: "Circulation";
	parameter "Part des voitures qui croisent l'itinéraire" var: part_vers_itineraire init: 0.5 min: 0.0 max: 1.0 category: "Circulation";
	parameter "Part de conducteurs avec GPS" var: part_gps init: 0.3 min: 0.0 max: 1.0 category: "Circulation";
	parameter "Stratégie de l'ambulance" var: strategie_ambulance init: "itinéraire fixe" among: ["itinéraire fixe", "GPS adaptatif"] category: "Ambulance";
	parameter "Sensibilité aux bouchons (0 à 1)" var: sensibilite_ambulance init: 0.6 min: 0.0 max: 1.0 category: "Ambulance";
	parameter "Pause entre deux missions (s)" var: delai_entre_missions init: 60.0 min: 0.0 max: 3600.0 category: "Ambulance";
	parameter "Enregistrer les missions (CSV)" var: sauver_csv init: true category: "Ambulance";

	output {
		display "Ville" type: opengl background: rgb(20, 20, 30) {
			species batiment aspect: defaut refresh: false;
			species route aspect: defaut;
			graphics "itineraire" {
				// itinéraire suivi par l'ambulance (le même dans tous les scénarios)
				draw itineraire_reference.shape color: rgb(0, 255, 255, 120) width: 8.0;
				draw circle(30.0) at: point_depart color: #yellow border: #red;
				draw "DÉPART" at: point_depart + {35.0, 0.0} color: #yellow;
			}
			species hopital aspect: defaut;
			species voiture aspect: defaut;
			species ambulance aspect: defaut;
			graphics "legende" {
				float x <- world.shape.width * 0.02;
				float y <- world.shape.height * 0.04;
				float h <- world.shape.height * 0.03;
				draw scenario + "  |  " + current_date.hour + "h" + ((current_date.minute < 10) ? "0" : "") + current_date.minute
					+ ((current_date.second < 10) ? ":0" : ":") + current_date.second at: {x, y} color: #white;
				draw "Cyan : itinéraire de l'ambulance. Blanc : trajet déjà parcouru." at: {x, y + h} color: #cyan;
			}
		}
		display "Temps moyen" refresh: every(10 #cycles) {
			chart "Temps moyen d'intervention (min)" type: histogram {
				data "temps moyen" value: empty(temps_interventions) ? 0.0 : mean(temps_interventions) color: #blue;
			}
		}
		monitor "Scénario" value: scenario;
		monitor "Missions terminées" value: nb_missions;
		monitor "Longueur de l'itinéraire (m)" value: int(longueur_itineraire);
		monitor "Référence sans circulation (min)" value: temps_reference with_precision 2;
		monitor "Temps moyen (min)" value: (empty(temps_interventions) ? 0.0 : mean(temps_interventions)) with_precision 2;
		monitor "Pire mission (min)" value: (empty(temps_interventions) ? 0.0 : max(temps_interventions)) with_precision 2;
		monitor "Retard moyen (min)" value: (empty(temps_interventions) ? 0.0 : mean(temps_interventions) - temps_reference) with_precision 2;
		monitor "Voitures" value: length(voiture);
	}
}

// ---------- Un scénario par expérience ----------
experiment Scenario_1_Sans_Circulation parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Sans circulation" read_only: true category: "Scénario";
}

experiment Scenario_2_Circulation_Normale parent: Base type: gui {
	parameter "Scénario" var: scenario init: "Circulation normale" read_only: true category: "Scénario";
}
