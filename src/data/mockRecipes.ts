import type { Recipe } from '../types/recipe';

export const mockRecipes: Recipe[] = [
  {
    slug: 'thit-kho-tau',
    title: 'Thịt Kho Tàu (Caramelized Pork Belly & Eggs)',
    description:
      'Tender pork belly and soft-boiled eggs braised gently in coconut water and rich caramel sauce—a comforting family staple served over steamed jasmine rice.',
    tags: ['vietnamese', 'comfort', 'braised', 'dinner', 'meal-prep'],
    images: ['/images/thit-kho.svg'],
    prepTime: '20 mins',
    cookTime: '1 hr 15 mins',
    servings: 6,
    ingredients: {
      meat: [
        { name: 'Pork belly', amount: '2 lbs', note: 'cut into 1.5-inch cubes' },
      ],
      veggie: [
        { name: 'Shallots', amount: '3 cloves', note: 'minced' },
        { name: 'Garlic', amount: '4 cloves', note: 'minced' },
        { name: 'Scallions', amount: '2 stalks', note: 'for garnish' },
      ],
      fruit: [
        { name: 'Fresh coconut water', amount: '2 cups', note: 'unsweetened' },
      ],
      other: [
        { name: 'Large eggs', amount: '6', note: 'hard-boiled and peeled' },
        { name: 'Fish sauce', amount: '3 tbsp' },
        { name: 'Granulated sugar', amount: '3 tbsp', note: 'for caramel' },
        { name: 'Black pepper', amount: '1 tsp', note: 'freshly cracked' },
        { name: 'Steamed jasmine rice', amount: 'to serve' },
      ],
    },
    instructions: [
      'Marinate cubed pork belly with minced shallots, garlic, 2 tbsp fish sauce, 1 tbsp sugar, and black pepper for at least 30 minutes.',
      'In a heavy Dutch oven over medium heat, melt 2 tbsp sugar with 1 tbsp water until it turns a deep amber caramel.',
      'Carefully add the marinated pork belly and sear for 4–5 minutes until evenly coated in caramel.',
      'Pour in the coconut water and enough water to just submerge the pork. Bring to a gentle boil, skim any foam, then lower heat to a simmer.',
      'Cover partially and braise for 45 minutes. Add the peeled boiled eggs and remaining 1 tbsp fish sauce, then simmer uncovered for another 25–30 minutes until the pork is melt-in-your-mouth tender.',
      'Garnish with sliced scallions and crack extra black pepper over the top before serving with hot jasmine rice.',
    ],
    notes: 'Tastes even deeper the next day after resting overnight in the fridge.',
  },
  {
    slug: 'goi-cuon',
    title: 'Gỏi Cuốn (Fresh Herb & Shrimp Spring Rolls)',
    description:
      'Translucent rice paper rolls packed with poached shrimp, vermicelli, crisp greens, sweet mango slices, and aromatic mint—paired with creamy peanut dipping sauce.',
    tags: ['vietnamese', 'fresh', 'no-cook-friendly', 'appetizer', 'summer'],
    images: [
      '/images/goi-cuon-1.svg',
      '/images/goi-cuon-2.svg',
      '/images/goi-cuon-3.svg',
    ],
    prepTime: '35 mins',
    cookTime: '10 mins',
    servings: 4,
    ingredients: {
      meat: [
        { name: 'Large shrimp', amount: '1 lb', note: 'peeled, deveined, halved lengthwise' },
        { name: 'Pork loin', amount: '1/2 lb', note: 'optional, thinly sliced' },
      ],
      veggie: [
        { name: 'Butter lettuce', amount: '1 head', note: 'washed and dried' },
        { name: 'Fresh mint leaves', amount: '1 bunch' },
        { name: 'Cilantro', amount: '1 bunch' },
        { name: 'Cucumber', amount: '1', note: 'julienned' },
        { name: 'Garlic chives', amount: '1 small bunch', note: 'cut into 4-inch lengths' },
      ],
      fruit: [
        { name: 'Ripe mango', amount: '1', note: 'cut into thin strips' },
        { name: 'Lime', amount: '1', note: 'juiced for dipping sauce' },
      ],
      other: [
        { name: 'Rice paper wrappers', amount: '16 sheets', note: '8.5-inch round' },
        { name: 'Rice vermicelli noodles', amount: '4 oz', note: 'cooked and cooled' },
        { name: 'Creamy peanut butter', amount: '1/3 cup' },
        { name: 'Hoisin sauce', amount: '2 tbsp' },
        { name: 'Warm water', amount: '3–4 tbsp', note: 'to thin sauce' },
      ],
    },
    instructions: [
      'Boil vermicelli noodles according to package directions, rinse in cold water, and drain thoroughly.',
      'Simmer shrimp (and pork loin if using) in salted water for 2–3 minutes until just opaque. Cool and slice shrimp in half lengthwise.',
      'Whisk peanut butter, hoisin sauce, lime juice, and warm water until smooth and dippable.',
      'Briefly dip one rice paper wrapper in warm water for 3–5 seconds and lay flat on a damp board.',
      'Layer lettuce, vermicelli, cucumber, mango, mint, and cilantro on the bottom third. Fold sides inward, place shrimp and chives near the upper edge, and roll tightly.',
      'Serve immediately alongside the peanut-hoisin dipping sauce, or cover with a damp towel for up to 2 hours.',
    ],
    notes: 'Keep your rolling board slightly damp—never soaking wet—so rice paper stays pliable without tearing.',
  },
  {
    slug: 'canh-chua-ca',
    title: 'Canh Chua Cá (Sweet & Sour Tamarind Fish Soup)',
    description:
      'Bright, fragrant Mekong-style sour soup balanced with ripe pineapple, tomatoes, crisp okra, aromatic rice paddy herb, and flaky white fish.',
    tags: ['vietnamese', 'soup', 'comfort', 'dinner', 'light'],
    images: [],
    prepTime: '20 mins',
    cookTime: '25 mins',
    servings: 4,
    ingredients: {
      meat: [
        { name: 'Catfish or cod fillets', amount: '1.25 lbs', note: 'cut into 2-inch chunks' },
      ],
      veggie: [
        { name: 'Okra', amount: '6 pods', note: 'sliced diagonally' },
        { name: 'Bean sprouts', amount: '1.5 cups' },
        { name: 'Celery or elephant ear stems', amount: '2 stalks', note: 'thinly sliced' },
        { name: 'Rice paddy herb (ngò om) & sawtooth herb', amount: '1 small handful', note: 'chopped' },
        { name: 'Garlic', amount: '3 cloves', note: 'sliced and fried golden' },
      ],
      fruit: [
        { name: 'Fresh pineapple', amount: '1.5 cups', note: 'cored and wedged' },
        { name: 'Ripe tomatoes', amount: '2 medium', note: 'quartered' },
        { name: 'Tamarind pulp', amount: '2 tbsp', note: 'soaked in 1/2 cup warm water, strained' },
      ],
      other: [
        { name: 'Fish sauce', amount: '2.5 tbsp' },
        { name: 'Sugar', amount: '1.5 tbsp' },
        { name: 'Neutral oil', amount: '1 tbsp' },
        { name: 'Water or light fish stock', amount: '6 cups' },
      ],
    },
    instructions: [
      'Fry sliced garlic in oil until crisp and golden; set garlic chips aside and keep the fragrant oil in the pot.',
      'Pour water into the pot and bring to a boil. Stir in strained tamarind liquid, fish sauce, and sugar.',
      'Add pineapple wedges and tomatoes; simmer for 5 minutes to infuse the broth with sweet-tart flavor.',
      'Gently slide in the fish chunks and simmer over medium-low heat for 6–8 minutes until flaky.',
      'Add okra and celery stems for the final 2–3 minutes so they stay vibrant and tender-crisp.',
      'Turn off heat, fold in bean sprouts, chopped herbs, and crispy fried garlic. Serve hot with jasmine rice.',
    ],
    notes: 'This recipe card has zero photos by design—our cozy botanical fallback card handles text-first family recipes cleanly.',
  },
  {
    slug: 'pho-bo-nhanh',
    title: 'Quick Weeknight Phở Bò',
    description:
      'A fragrant, toasted-spice beef noodle soup simmered in under an hour without sacrificing deep star anise and charred ginger warmth.',
    tags: ['vietnamese', 'soup', 'noodles', 'comfort', 'dinner'],
    images: ['/images/pho-bo-1.svg', '/images/pho-bo-2.svg'],
    prepTime: '15 mins',
    cookTime: '45 mins',
    servings: 4,
    ingredients: {
      meat: [
        { name: 'Thinly sliced ribeye or sirloin', amount: '3/4 lb', note: 'partially frozen for paper-thin slicing' },
        { name: 'Beef meatballs (bò viên)', amount: '8 oz', note: 'halved' },
      ],
      veggie: [
        { name: 'Yellow onion', amount: '1 large', note: 'halved and charred' },
        { name: 'Fresh ginger', amount: '3-inch piece', note: 'halved lengthwise and charred' },
        { name: 'Scallions & cilantro', amount: '1 bunch', note: 'thinly sliced' },
        { name: 'Thai basil & bean sprouts', amount: 'for serving' },
      ],
      fruit: [
        { name: 'Lime', amount: '2', note: 'cut into wedges' },
      ],
      other: [
        { name: 'Low-sodium beef broth', amount: '8 cups' },
        { name: 'Flat rice noodles (bánh phở)', amount: '12 oz' },
        { name: 'Whole star anise', amount: '3 pods' },
        { name: 'Cinnamon stick', amount: '1' },
        { name: 'Coriander seeds', amount: '1 tbsp' },
        { name: 'Rock sugar', amount: '1 tbsp' },
        { name: 'Fish sauce', amount: '2 tbsp' },
      ],
    },
    instructions: [
      'Char the halved onion and ginger directly under a broiler or in a dry cast-iron skillet until deeply blistered.',
      'Toast star anise, cinnamon stick, and coriander seeds in the soup pot for 2 minutes until fragrant.',
      'Pour in beef broth, add charred onion and ginger, rock sugar, and fish sauce. Simmer gently covered for 35 minutes.',
      'Strain the aromatics out of the broth, return to a bare simmer, and warm the beef meatballs in the broth for 5 minutes.',
      'Cook rice noodles separately until tender, drain, and divide into warm bowls.',
      'Top noodles with raw sliced beef, meatballs, scallions, and cilantro, then ladle boiling broth directly over the beef to cook it gently. Serve with lime, basil, and bean sprouts.',
    ],
  },
  {
    slug: 'che-xoai-cot-dua',
    title: 'Mango Sticky Rice Parfait (Chè Xoài Cốt Dừa)',
    description:
      'Warm salted coconut sticky rice layered with juicy Ataulfo mango cubes and toasted sesame seeds—an effortless botanical dessert.',
    tags: ['dessert', 'sweet', 'vegetarian', 'gluten-free', 'summer'],
    images: ['/images/che-xoai.svg'],
    prepTime: '15 mins',
    cookTime: '25 mins',
    servings: 4,
    ingredients: {
      meat: [],
      veggie: [],
      fruit: [
        { name: 'Ripe sweet mangoes', amount: '2 large', note: 'peeled and diced' },
        { name: 'Coconut milk', amount: '1 can (13.5 oz)', note: 'full-fat' },
      ],
      other: [
        { name: 'Thai sweet glutinous rice', amount: '1.5 cups', note: 'soaked 2 hours or overnight' },
        { name: 'Granulated sugar', amount: '3 tbsp' },
        { name: 'Fine sea salt', amount: '1/2 tsp' },
        { name: 'Toasted white sesame seeds', amount: '1 tbsp' },
      ],
    },
    instructions: [
      'Steam soaked glutinous rice in a steamer lined with cheesecloth for 20–25 minutes until glossy and tender.',
      'Warm 1 cup coconut milk with sugar and 1/4 tsp salt over low heat until dissolved (do not boil).',
      'Fold the warm sweet coconut milk into the steamed rice, cover, and let absorb for 15 minutes.',
      'Simmer the remaining coconut milk with the remaining pinch of salt (and 1 tsp cornstarch slurry if thicker sauce is desired) for a rich topping drizzle.',
      'Spoon warm sticky rice into bowls, top generously with diced mango, drizzle with salted coconut cream, and finish with toasted sesame seeds.',
    ],
  },
  {
    slug: 'ca-hoi-sot-bo-chanh',
    title: 'Herb-Seared Salmon with Citrus Avocado Salsa',
    description:
      'Crisp-skinned salmon fillets paired with a bright, herby avocado, blood orange, and scallion salsa for busy evenings.',
    tags: ['quick', 'dinner', 'healthy', 'gluten-free'],
    images: [],
    prepTime: '10 mins',
    cookTime: '12 mins',
    servings: 2,
    ingredients: {
      meat: [
        { name: 'Skin-on salmon fillets', amount: '2 (6 oz each)', note: 'patted dry' },
      ],
      veggie: [
        { name: 'Scallions', amount: '2 stalks', note: 'finely sliced' },
        { name: 'Fresh cilantro', amount: '1/4 cup', note: 'chopped' },
        { name: 'Jalapeño', amount: '1/2', note: 'finely minced, optional' },
      ],
      fruit: [
        { name: 'Avocado', amount: '1 ripe', note: 'diced' },
        { name: 'Blood orange or navel orange', amount: '1', note: 'segmented and diced' },
        { name: 'Lime', amount: '1', note: 'zested and juiced' },
      ],
      other: [
        { name: 'Olive oil', amount: '1.5 tbsp' },
        { name: 'Kosher salt & black pepper', amount: 'to taste' },
        { name: 'Honey', amount: '1 tsp' },
      ],
    },
    instructions: [
      'Toss diced avocado, orange segments, scallions, cilantro, jalapeño, lime juice, lime zest, honey, and a pinch of salt in a bowl.',
      'Season salmon fillets evenly with kosher salt and black pepper.',
      'Heat olive oil in a skillet over medium-high heat. Sear salmon skin-side down for 4–5 minutes until crisp and golden.',
      'Flip and cook another 2–3 minutes until medium-rare in the center.',
      'Plate salmon skin-side up and spoon the citrus avocado salsa generously alongside.',
    ],
  },
];
