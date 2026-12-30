# Codebook for Q25 ("Is there anything else you'd like to tell us?")

Every comment that was not a stock phrase was read and coded individually. A comment gets every code that applies, and at least one. Comments that consist only of a stock phrase ("no", "n/a", "thank you", "nothing to add"; the full list prints from `export-comments.R`) are coded `nothing` automatically and were checked by reading the distinct list.

Codes are descriptive: they record what a participant said, not why.

## Food and menu
- `more_options`: wants more or different meal options, or names a food they would have wanted instead (beef, pork, fish, pizza, salad, dessert).
- `spicy`: objects to the spice (jalapeño, sriracha) or asks for a mild option.
- `cilantro`: objects to cilantro.
- `cant_eat`: a dietary restriction, allergy, or sensitivity (gluten, soy, low-carb, a sensitive stomach) rules out one or both meals.
- `dislikes_menu`: dislikes both meals, the cuisine, or the ingredients in general (beyond spice or cilantro alone).
- `likes_food`: says something positive about the food.
- `same_dish`: remarks that the two meals are the same or similar dish, differing only in the protein, approvingly or not. Saying only that an ingredient was in both meals is not enough.
- `wants_info`: asks for pictures, spice levels, allergen labels, more ingredient detail, or the ability to customize (remove ingredients, sauces on the side), including complaints that an ingredient could not be removed.
- `liked_descriptions`: praises the ingredient lists or the descriptions.
- `unfamiliar_food`: says they do not know the dish or some of its ingredients.

## Tofu, meat, and vegetarian options
- `tofu_negative`: dislikes, distrusts, or has never tried tofu, or says most people do not like it.
- `tofu_positive`: likes tofu or says the tofu dish sounds good.
- `prefers_meat`: prefers chicken or meat, or says most people do, without a tofu-specific reason.
- `protein`: cites protein content as a reason (not "protein" used to mean the chicken or tofu).
- `other_plant`: says a different plant-based option would be better (beans, hummus, a meat substitute), or that tofu would suit a different dish.
- `glad_veg_option`: glad there is a vegetarian or vegan option, or is vegetarian or vegan and happy with the tofu.

## Presentation and messages
- `checkbox`: (Treatment 2) comments on the checkbox format: wants both options shown, wants two boxes, or found unchecking confusing.
- `wrong_meal`: says they misread or misclicked the meal choice, got a meal they did not intend, or were unsure which meal they had chosen. Misclicks on other questions, including the question asking which meal they chose, are `survey`.
- `noticed_default`: mentions that tofu was pre-selected or the default, without saying how they felt about it.
- `disliked_default`: objects to tofu being the default, or asks for the options to be presented as equals, without saying they felt pushed.
- `felt_steered`: felt pushed, pressured, guilted, or judged, or says the organizers wanted them to pick tofu.
- `liked_default`: approves of tofu as the default.
- `presentation_moved`: says the presentation made them choose tofu or lean toward it.
- `message_objection`: objects to the message itself (a lecture, virtue signaling, politics, propaganda).
- `message_approval`: approves of the sustainability or inclusivity message.
- `message_other`: (Treatments 3 and 4) responds to the message without approving or objecting (says it was news, doubts it would work, finds the menu inconsistent with it).
- `less_sustainable`: acknowledges their choice is less sustainable, wishes they had made the sustainable choice, or says they care about the environment but chose meat. In Treatments 1 to 3 nothing prompted this.
- `inclusion_objection`: says catering to people with restrictions is not appropriate.
- `guessed`: guesses the study's purpose or says the presentation was deliberate.

## Other
- `free_meal`: says the meal being free, or being fed at all, makes them content or shapes their choice.
- `tried_new`: chose tofu, or would, to try something new.
- `rating_mismatch`: the comment plainly contradicts the participant's rating of their chosen meal (e.g., "I love chicken ban mi!" from someone extremely dissatisfied with the chicken).
- `survey`: about the survey itself (clear, fun, realistic, a misclick on another question), or thanks or good wishes addressed to the researchers ("Thank you for the opportunity", "Good luck with your research"). A bare "thanks" does not count.
- `nothing`: says nothing, in words beyond the stock phrases ("Not that I can think of", "No feedback"), with or without a bare "thanks".
- `other`: none of the above.
