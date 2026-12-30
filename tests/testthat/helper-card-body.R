# A card's body as the builder draws it: spec_card() with what the card knows
card_body <- function(cid, fn, it, choices = NULL, lang = "en", ard = list(), fixed_link = NULL) {
  spec_card(cid, fn, it, lang = lang,
            ctx = list(choices = choices, ard = ard, fixed_link = fixed_link))
}
