# Second-pass audit, 2026-12-17

After the first pass, every comment was reread grouped by code (`audit-by-code.R`), and keyword hits that lacked the matching code were read (`audit-keywords.R`). 39 comments were recoded, one code was added (`message_other`), and several definitions in `codebook.md` were tightened to match how they had been applied. 200 and 553 had been coded `wrong_meal`, but their meal matches what they meant to order; they misclicked the later question asking which meal they chose, which the codebook counts as `survey`.

| ID | Before | After | Comment (first 90 characters) |
|---|---|---|---|
| 45 | unfamiliar_food;same_dish;likes_food | unfamiliar_food;same_dish;likes_food;prefers_meat | It took me a bit to analyze the meal choices as I am not familiar with the cuisine. They l |
| 65 | more_options | more_options;cant_eat | Not enough variety. People have allergies, sensitivities, and medical restrictions. |
| 89 | tofu_positive;prefers_meat | tofu_positive;prefers_meat;free_meal | I like tofu also but if I don't have to pay I'm choosing chicken. |
| 119 | more_options;spicy | more_options;spicy;same_dish | I like chicken and tofu both, but not sure about just having one type of meal to choose fr |
| 136 | cilantro;same_dish | cilantro;wants_info | I have the "cilantro tastes like soap" gene, both dishes had cilantro (and in dishes that  |
| 143 | other | glad_veg_option | Vegan, vegetarian, and healthier options could make all the difference in reducing the num |
| 147 | likes_food | likes_food;tofu_positive | A tofu banh mi sounds really good. |
| 200 | wrong_meal | survey | I meant to select the non tofu choice. Sorry about that. You guys had them in a different  |
| 295 | tofu_positive | tofu_positive;other_plant | I love tofu, but it seems odd to pair it with bread. |
| 308 | cant_eat | cant_eat;tofu_positive | Hypothetically, I would be interested in the combination of ingredients, textures, and fla |
| 311 | tofu_negative;other_plant;protein | tofu_negative;other_plant;protein;survey | Hi. Yes, I don't always enjoy tofu, especially when it's soft. I would prefer some hummus, |
| 319 | dislikes_menu | dislikes_menu;tofu_negative | I really don't like chicken or tofu I would be disappointed to only have these two options |
| 345 | other | other;survey | While the choice seems ok, I think I could work around anything I don't like and make the  |
| 354 | unfamiliar_food | unfamiliar_food;tofu_negative | While Banh Mi sandwiches are more mainstream, many in the US may still be unfamiliar with  |
| 404 | tofu_positive;dislikes_menu | tofu_positive;dislikes_menu;other_plant | I love tofu, but I've never had tofu on baguette, so the idea of tofu+baguette does not so |
| 436 | checkbox | checkbox;wrong_meal | I hope I didn't misread or misclick. I'm pretty sure I got the Tofu... |
| 467 | checkbox;wrong_meal | checkbox;wrong_meal;prefers_meat | You gave two options on the second page - the tofu would be a disappointment over the chic |
| 494 | dislikes_menu | dislikes_menu;survey | I would not use that catering service for my needs. Thank you for this opportunity. |
| 509 | likes_food;other | likes_food;less_sustainable | They both sound really great. I do try to limit my meat consumption for environmental and  |
| 553 | wrong_meal | survey | I accidentally clicked tofu when I should have clicked chicken on a previous screen. I tri |
| 557 | cilantro | cilantro;cant_eat;wants_info | Hopefully they'd be able to remove the cilantro from the bahn mi, I'm highly allergic |
| 567 | survey | survey;likes_food | This survey made me hungry, thanks alot!! |
| 576 | survey | nothing | Hawuh. Thanks. |
| 608 | likes_food | likes_food;prefers_meat | That chicken sounds fabulous! The vegan option also sounds good. Just not as good. |
| 609 | likes_food;message_approval | likes_food;message_approval;prefers_meat | It was great that there were two delicious choices. I preferred the chicken but the Tofu w |
| 641 | likes_food;survey | likes_food;survey;tofu_positive | The tofu banh mi looked good and the setup was easy to follow. |
| 645 | spicy | spicy;wants_info | i would prefer to remove the jalapeños, which is the only reason it's not extremely satisf |
| 664 | inclusion_objection;tofu_positive | inclusion_objection;tofu_positive;survey | I think the vast majority of people in my area would prefer the chicken. Not sure how appr |
| 708 | spicy | spicy;survey | no, Just check your prolific messages about this study for me in regard to what I picked a |
| 732 | other | other_plant | If was something other than a Banh Mi I would have given stronger consideration for the To |
| 739 | other | message_other | Didn't realize Tofu and the like had anything to do with green emissions |
| 755 | cilantro | cilantro;wants_info | Cilantro should never be an ingredient that cannot be removed. It's disgusting and tastes  |
| 766 | unfamiliar_food;other | unfamiliar_food;message_other | There were a lot of ingredients that the average person would probably not be familiar wit |
| 779 | other | survey | Unrealistic situation |
| 813 | other | message_other | It's strange to be concerned about environmental harm but also offer a chicken meal anyway |
| 819 | other | dislikes_menu | People may not like banh mi. |
| 830 | cilantro;spicy;same_dish | cilantro;spicy | While I am not allergic to anything, I do no enjoy the flavor of cilantro which tastes lik |
| 831 | likes_food | likes_food;survey | Sounds like an interesting meal! I am allergic to shellfish and dairy, I had forgotten to  |
| 832 | survey | nothing | I have nothing to add here. Thank you very much! |
