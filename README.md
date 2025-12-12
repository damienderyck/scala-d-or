# Scala d'or  - Movie Night App

**Scala d'or** is a collaborative web application designed to help groups of friends decide which movie to watch using democratic voting algorithms.

---

## How to start the app

### Prerequisites
* **JDK 17** (or higher) installed. *Required for Scala 3 compatibility.*
* **sbt** (Scala Build Tool) installed.

### Launch Instructions
1. Open a terminal at the **root** of the project.
2. Run the application with a single command:
   sbit --client run
Wait for the server to start (you should see a message like Server started...).

Open your web browser and navigate to: http://localhost:8080


#### User Tutorial
Here is a guide on how to use the application features.

Step 1: Lobby Configuration
The first player to connect is the Creator. The lobby displays the Game Configuration card:

Select Voting Method: Choose between Borda Count, Copeland, or Kemeny-Young by clicking the corresponding button.

Select Round Count: Choose the duration of the game (1, 2, or 3 Rounds).

Once players have joined, click the START GAME button.

---

Step 2: Ranking Movies (Dynamic Tier-list)
In each round, you receive a selection of movies.

Select: Click on posters to define your Top 5. If fewer than 5 movies are available (e.g., in the final round), the limit adjusts automatically.

Comment: A text box is available below each poster to explain your choice.

Submit: The "Submit Ranking" button turns gold only when you have selected the required number of movies.

---

Step 3: Final Results
After all rounds are completed, the application computes the ultimate winner. The final screen displays:

The Scala d'or winning movie details.

The embedded YouTube trailer.

All comments made by players regarding this specific movie throughout the game.


## Proposal

### User stories
As a group of friends starting a movie night, we want to join the same session and vote which movie to watch.

We choose how many rounds we want, and the suffrage method. We start the game.

As a player entering a round, I want to rank the five proposed movies in a tier list.

Depending on my clicking order, this creates my ranking. I then submit it.

As a player, I can optionally add a short comment to each movie to justify and explain my ranking.

I wait for everybody to finish voting, and then go through the next round.

As a group finishing all rounds, we want to see the final chosen movie computed by the selected suffrage method, so that we can quickly pick a film that best matches everyone’s tastes, and minimizes disagreement !

### Requirements
At the start of a session, the game creator chooses number of rounds to play (1, 2, or 3) and voting method (Borda, Copeland, Kemeny).

Once the round count is chosen, the backend starts Round 1 and sends each player the same random selection of 5 movies from the database.

Each movie must include metadata (title, director, year, actors, synopsis, poster image).

Each player must rank the 5 movies by clicking in order (first click = top 1) and then submit their ranking.

Each player may optionally add comments when ranking, these comments are displayed on the results screen after the round completes.

When all players have submitted, the backend aggregates rankings using the chosen voting method.

At the end of each round, the round winner is stored before starting the next round (if any).

When all rounds are finished, the final winner must be computed based on overall rankings through a last round (or not if the the number of rounds to play is 1).

The results screen must show the final winning movie and a summary of how the ranking method produced this result.

### Roles
Jules: Implements the session system and game logic, including selecting the number of rounds, handling player comments, and the state machine that transitions between lobby, rounds, waiting phases, and final results.

Damien: Builds and populates the "database" with copyright-free movies, handles serialization of movie metadata, and implements the random selection of five movies per round.

Elyes: Implements the different condorcet-consistent ranking algorithms, aggregates player rankings each round, and computes the final chosen movie.

Swann: Designs and implements the user interface (game-strat page, tier-list ranking screen, waiting screen, result screen), manages user sessions, and integrates all backend APIs.

## Mock-ups
![](mockups/screenshot_lobby_wiring.png)
![](mockups/screenshot_ranking.png)
![](mockups/screenshot_final_result.png)

## Old mock-ups

![](mockups/app.png)