# Analysis Overview

This project uses NFL data from the 2020–2025 regular seasons, sourced from the nflverse packages, to look at 4th-down decisions and what drives winning.

We built four models: 4th-down go-for-it model: a logistic regression that predicts whether a team goes for it on 4th down, based on field position, yards to go, quarter, score, time left and timeouts.

4th-down success model: predicts whether a 4th-down attempt is converted. We compared logistic regression (accuracy 0.637) with a tuned decision tree (accuracy 0.616), and the logistic model did better.

Win probability model: predicts the chance that the team with the ball wins, based on the situation before the snap (score, time left, down, distance, field position, timeouts, home/away and the point spread). Additionally, analyses how fourth down decision making affects game outcome.

All the data is loaded directly so there are no data files found in the repo.

By Ross Bernstein and Noah Noble.
