# College-to-Pro Pitch Translation Model (Project Plan)

**Goal:** Predict how a college pitcher's stuff will translate to pro ball, and which parts of it player development can realistically improve.

## Where it starts

- **D1 Dashboard** ([d1dashboard.duckdns.org](http://d1dashboard.duckdns.org)) is a website I built in R and Shiny from more than 4 million Division I TrackMan pitches, with player pages, Stuff+ grades, and leaderboards.
- Its **draft tab** matches every drafted player and undrafted free agent to his college TrackMan data.
- My **DiamondCloud** sites already grade those same pitchers in Single-A and Triple-A with one Pro Stuff+ model.

So the college data and the pro data are already lined up for the same pitchers.

## The three parts

1. **Clean the data.** Every college park sets up TrackMan a little differently, so I would adjust for each park by comparing the same pitchers at different parks.
2. **Model how pitches translate.** Using pitchers who made it to affiliated ball, I would look at how each college pitch's velocity, movement, release, and approach angle relate to its pro results, like whiff rate and run value, and which traits still hold up against better hitters.
3. **Separate what can change from what can't.** Arm slot and extension rarely change, but pitch usage, adding a cutter, or better spin efficiency can be taught. With a team's Hawk-Eye and KinaTrax data, I would look at which changes players actually made after signing and which ones stuck.

## End result

A draft and pro scouting tool that answers two questions:

- How good is this pitcher's stuff right now?
- How good can a development staff make it?

That's the bet a team makes on every pitcher it drafts, and I believe a model like this could help answer it for every pitcher on the board.
