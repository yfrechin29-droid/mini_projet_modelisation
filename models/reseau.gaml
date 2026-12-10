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
	int nb_voitures <- 200;
	int nb_velos <- 100;

	init {
		loop geom over: osmfile {
			if (string(geom get "amenity") = "hospital") {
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

		write "Routes : " + length(route) + " | Bâtiments : " + length(batiment) + " | Hôpitaux : " + length(hopital);

		reseau_routier <- as_edge_graph(route);

		create voiture number: nb_voitures {
			location <- any_location_in(one_of(route));
		}
		create velo number: nb_velos {
			location <- any_location_in(one_of(route));
		}
	}
}

species route {
	string type;
	aspect defaut { draw shape color: #gray; }
}

species batiment {
	aspect defaut { draw shape color: rgb(200, 200, 210) border: #darkgray; }
}

species hopital {
	aspect defaut {
		draw shape color: #red;
		draw circle(25) at: location color: #red border: #white;
		draw "H" at: location + {-8, 8, 5} color: #white font: font("Arial", 20, #bold);
	}
}

species voiture skills: [moving] {
	point destination;
	float vitesse <- rnd(30.0, 50.0) #km / #h;

	reflex choisir_destination when: destination = nil {
		destination <- any_location_in(one_of(batiment));
	}

	reflex rouler when: destination != nil {
		// interaction locale : je ralentis s'il y a du monde autour de moi
		int voisins <- length((voiture + velo) at_distance 20.0);
		float vitesse_reelle <- vitesse / (1 + voisins * 0.3);
		do goto target: destination on: reseau_routier speed: vitesse_reelle;
		if (location distance_to destination < 5.0) { destination <- nil; }
	}

	aspect defaut { draw circle(6) color: #red; }
}

species velo skills: [moving] {
	point destination;
	bool prudent <- flip(0.5);   // stratégie personnelle
	float vitesse <- rnd(12.0, 22.0) #km / #h;

	reflex choisir_destination when: destination = nil {
		destination <- any_location_in(one_of(batiment));
	}

	reflex rouler when: destination != nil {
		float v <- vitesse;
		if (prudent and !empty(voiture at_distance 15.0)) { v <- vitesse * 0.5; }
		do goto target: destination on: reseau_routier speed: v;
		if (location distance_to destination < 5.0) { destination <- nil; }
	}

	aspect defaut { draw triangle(8) color: prudent ? #green : #blue; }
}

experiment Carte type: gui {
	parameter "Nombre de voitures" var: nb_voitures min: 1 max: 2000;
	parameter "Nombre de vélos" var: nb_velos min: 0 max: 1000;
	output {
		display carte type: opengl background: #white {
			species batiment aspect: defaut;
			species route aspect: defaut;
			species hopital aspect: defaut;
			species voiture aspect: defaut;
			species velo aspect: defaut;
		}
	}
}