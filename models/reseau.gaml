model reseau

global {
	map<string, list> filtrage <- map([
		"highway"::["primary", "secondary", "tertiary", "residential", "unclassified", "living_street", "service"],
		"building"::["yes", "house", "apartments", "residential", "commercial", "hospital"],
		"amenity"::["hospital"]
	]);
	file<geometry> osmfile <- file<geometry>(osm_file("../includes/map.osm", filtrage));
	geometry shape <- envelope(osmfile);

	graph reseau_routier;
	list<geometry> routes_ok;
	int nb_voitures <- 200;
	int nb_velos <- 100;
	int nb_pietons <- 300;
	int nb_bus <- 3;
	int nb_arrets <- 8;

	init {
		loop geom over: osmfile {
			string amenite <- string(geom get "amenity");
			if (amenite = "hospital") {
				create hopital with: [shape::geom];
			}
			string type_route <- string(geom get "highway");
			string type_bat <- string(geom get "building");
			if (type_route != nil and length(geom.points) > 1) {
				create route with: [shape::geom, type::type_route];
			} else if (type_bat != nil and length(geom.points) > 2) {
				create batiment with: [shape::geom];
			}
		}

		// fusion : si deux hôpitaux sont à moins de 300 m, on n'en garde qu'un
		loop h over: list(hopital) {
			if (!dead(h)) {
				ask hopital where (each != h and each distance_to h < 300.0) { do die; }
			}
		}

		// on ne garde que la partie du réseau où toutes les routes sont reliées
		reseau_routier <- main_connected_component(undirected(as_edge_graph(route)));
		routes_ok <- list<geometry>(reseau_routier.edges);

		write "Routes : " + length(route) + " (dont " + length(routes_ok) + " connectées) | Bâtiments : " + length(batiment)
			+ " | Hôpitaux : " + length(hopital);

		create arret number: nb_arrets {
			location <- any_location_in(one_of(routes_ok));
		}
		create bus number: nb_bus {
			ligne <- list(arret);
			index <- rnd(length(ligne) - 1);
			location <- ligne[index].location;
		}
		create voiture number: nb_voitures {
			location <- any_location_in(one_of(routes_ok));
		}
		create velo number: nb_velos {
			location <- any_location_in(one_of(routes_ok));
		}
		create pieton number: nb_pietons {
			location <- any_location_in(one_of(routes_ok));
		}
		
	}
}

species route {
	string type;
	aspect defaut { draw shape color: rgb(150, 150, 150); }
}

species batiment {
	aspect defaut { draw shape color: rgb(225, 225, 232) border: rgb(190, 190, 200); }
}

species hopital {
	aspect defaut {
		draw shape color: rgb(255, 200, 200) border: #red;
		draw circle(30) at: location color: #red border: #white;
		draw "H" at: location + {-10, 10, 5} color: #white font: font("Arial", 24, #bold);
	}
}

species arret {
	aspect defaut {
		draw square(22) color: #yellow border: #black;
		draw "A" at: location + {-6, 6, 5} color: #black font: font("Arial", 12, #bold);
	}
}

species voiture skills: [moving] {
	point destination;
	float vitesse <- rnd(30.0, 50.0) #km / #h;

	reflex choisir_destination when: destination = nil {
		destination <- any_location_in(one_of(routes_ok));
	}

	reflex rouler when: destination != nil {
		
		int voisins <- length((voiture + velo + bus) at_distance 20.0);
		float vitesse_reelle <- vitesse / (1 + voisins * 0.3);
		do goto target: destination on: reseau_routier speed: vitesse_reelle;
		if (location distance_to destination < 5.0) { destination <- nil; }
	}

	aspect defaut { draw rectangle(14, 8) color: #red border: #black; }
}

species velo skills: [moving] {
	point destination;
	float vitesse <- rnd(12.0, 22.0) #km / #h;

	reflex choisir_destination when: destination = nil {
		destination <- any_location_in(one_of(routes_ok));
	}

	reflex rouler when: destination != nil {
		
		float v <- empty(voiture at_distance 15.0) ? vitesse : vitesse * 0.5;
		do goto target: destination on: reseau_routier speed: v;
		if (location distance_to destination < 5.0) { destination <- nil; }
	}

	aspect defaut { draw triangle(14) color: #green border: #black; }
}

species bus skills: [moving] {
	list<arret> ligne;
	int index;
	int capacite <- 50;
	float vitesse <- 30 #km / #h;

	reflex rouler {
		arret cible <- ligne[index];
		int voisins <- length((voiture + velo) at_distance 20.0);
		point avant <- location;
		do goto target: cible.location on: reseau_routier speed: vitesse / (1 + voisins * 0.3);

		
		if (location = avant and location distance_to cible.location > 5.0) {
			index <- (index + 1) mod length(ligne);
		}

		if (location distance_to cible.location < 5.0) {
			
			ask pieton where (each.etat = "bus" and each.mon_bus = self and each.arret_descente = cible) {
				etat <- "marche";
				mon_bus <- nil;
			}
			
			int places <- capacite - (pieton count (each.mon_bus = self));
			ask places among (pieton where (each.etat = "attente" and each.arret_montee = cible)) {
				etat <- "bus";
				mon_bus <- myself;
			}
			index <- (index + 1) mod length(ligne);
			
		}
	}

	aspect defaut {
		draw rectangle(45, 18) color: #blue border: #white;
		draw "BUS " + (pieton count (each.mon_bus = self)) at: location + {-18, 5, 5} color: #white font: font("Arial", 11, #bold);
	}
}

species pieton skills: [moving] {
	point destination;
	string etat <- "choix";                     
	float vitesse <- rnd(3.5, 5.5) #km / #h;
	float seuil_marche <- rnd(300.0, 1200.0);  
	arret arret_montee;
	arret arret_descente;
	bus mon_bus;

	reflex choisir when: etat = "choix" {
		destination <- any_location_in(one_of(routes_ok));
		if (location distance_to destination < seuil_marche) {
			etat <- "marche";
		} else {
			arret_montee <- arret closest_to self;
			arret_descente <- arret closest_to destination;
			etat <- (arret_montee = arret_descente) ? "marche" : "vers_arret";
		}
	}

	reflex marcher when: etat = "marche" {
		do goto target: destination on: reseau_routier speed: vitesse;
		if (location distance_to destination < 5.0) { etat <- "choix"; }
	}

	reflex aller_a_l_arret when: etat = "vers_arret" {
		do goto target: arret_montee.location on: reseau_routier speed: vitesse;
		if (location distance_to arret_montee.location < 5.0) { etat <- "attente"; }
	}

	reflex dans_le_bus when: etat = "bus" and mon_bus != nil {
		location <- mon_bus.location;
	}

	aspect defaut {
		if (etat != "bus") { draw circle(4) color: (etat = "attente") ? #orange : #purple; }
	}
}

experiment Carte type: gui {
	parameter "Nombre de voitures" var: nb_voitures min: 1 max: 2000;
	parameter "Nombre de vélos" var: nb_velos min: 0 max: 1000;
	parameter "Nombre de piétons" var: nb_pietons min: 0 max: 2000;
	parameter "Nombre de bus" var: nb_bus min: 0 max: 20;
	parameter "Nombre d'arrêts" var: nb_arrets min: 2 max: 30;
	output {
		display carte type: opengl background: #white {
			species batiment aspect: defaut;
			species route aspect: defaut;
			species hopital aspect: defaut;
			species arret aspect: defaut;
			species pieton aspect: defaut;
			species velo aspect: defaut;
			species voiture aspect: defaut;
			species bus aspect: defaut;
		}
	}
}
