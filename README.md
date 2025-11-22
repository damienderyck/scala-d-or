## Proposal

### User stories

- As a group of friends starting a movie night, we want to join the same session and vote which movie to watch. 
- We choose how many rounds we want, and the suffrage method. We start the game.
- As a player entering a round, I want to rank the five proposed movies in a tier list.
- Depending on my clicking order, this creates my ranking. I then submit it.
- As a player, I can optionally add a short comment to each movie to justify and explain my ranking.
- I wait for everybody to finish voting, and then go through the next round.
- As a group finishing all rounds, we want to see the final chosen movie computed by the selected suffrage method, so that we can quickly pick a film that best matches everyone’s tastes, and minimizes disagreement !

### Requirements

- At the start of a session, the game creator chooses number of rounds to play (1, 2, or 3) and voting method (Borda, Copeland, Kemeny).
- Once the round count is chosen, the backend starts Round 1 and sends each player the same random selection of 5 movies from the database.
- Each movie must include metadata (title, director, year, actors, synopsis, poster image).
- Each player must rank the 5 movies by clicking in order (first click = top 1) and then submit their ranking.
- Each player may optionally add comments when ranking, these comments are displayed on the results screen after the round completes.
- When all players have submitted, the backend aggregates rankings using the chosen voting method.
- At the end of each round, the round winner is stored before starting the next round (if any).
- When all rounds are finished, the final winner must be computed based on overall rankings through a last round (or not if the the number of rounds to play is 1).
- The results screen must show the final winning movie and a summary of how the ranking method produced this result.

### Roles

 - Jules: Implements the session system and game logic, including selecting the number of rounds, handling player comments, and the state machine that transitions between lobby, rounds, waiting phases, and final results.
- Damien: Builds and populates the "database" with copyright-free movies, handles serialization of movie metadata, and implements the random selection of five movies per round.
- Elyes: Implements the different condorcet-consistent ranking algorithms, aggregates player rankings each round, and computes the final chosen movie.
- Swann: Designs and implements the user interface (game-strat page, tier-list ranking screen, waiting screen, result screen), manages user sessions, and integrates all backend APIs.

### Mock-ups

![](mockups/app.png)